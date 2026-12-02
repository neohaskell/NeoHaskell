use super::{InstallationOwner, PairIdentity, TransactionError, nix, process};
use crate::candidate::{self, NarMetadata, OutputPath, ParsedCandidate};
use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

pub(super) struct RegisteredRoot {
    pair: OutputPath,
    root: PathBuf,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum PathState {
    Valid,
    Missing,
    Mismatched,
}

#[derive(Debug, PartialEq, Eq)]
pub(super) struct CandidatePaths(BTreeMap<OutputPath, PathState>);

impl CandidatePaths {
    pub(super) fn review(&self, offline: bool) -> super::ReviewedChange {
        let count = |state| self.0.values().filter(|actual| **actual == state).count();
        super::ReviewedChange::CandidatePaths {
            valid: count(PathState::Valid),
            missing: count(PathState::Missing),
            mismatched: count(PathState::Mismatched),
            offline,
        }
    }

    fn outstanding(
        &self,
        expected: &BTreeMap<OutputPath, NarMetadata>,
    ) -> Result<Vec<&OutputPath>, TransactionError> {
        let mut pending = BTreeMap::new();
        let mut dependents = BTreeMap::<_, Vec<_>>::new();
        for (path, state) in &self.0 {
            if *state == PathState::Valid {
                continue;
            }
            let mut count = 0;
            for reference in expected[path].references() {
                if reference != path && self.0.get(reference) != Some(&PathState::Valid) {
                    dependents.entry(reference).or_default().push(path);
                    count += 1;
                }
            }
            pending.insert(path, count);
        }
        let count = pending.len();
        let mut ready: Vec<_> = pending
            .iter()
            .filter_map(|(&path, &count)| (count == 0).then_some(path))
            .collect();
        let mut index = 0;
        while let Some(&path) = ready.get(index) {
            for dependent in dependents.remove(path).into_iter().flatten() {
                let left = pending.get_mut(dependent).expect("outstanding dependent");
                *left -= 1;
                if *left == 0 {
                    ready.push(dependent);
                }
            }
            index += 1;
        }
        if ready.len() != count {
            return Err(TransactionError::Verification("candidate dependency order"));
        }
        Ok(ready)
    }
}

fn matches_nar(actual: &nix::ObservedNar, expected: &NarMetadata) -> bool {
    actual.hash == expected.hash()
        && actual.size == expected.size()
        && actual.references.iter().eq(expected.references())
}

impl InstallationOwner {
    pub(super) async fn observe(
        &self,
        lock: &super::Effects,
        operation: process::WorkerRequest,
    ) -> Result<process::OperationResult, TransactionError> {
        lock.process(operation).await
    }

    pub(super) async fn successful_observation(
        &self,
        lock: &super::Effects,
        operation: process::WorkerRequest,
    ) -> Result<Vec<u8>, TransactionError> {
        let result = self.observe(lock, operation).await?;
        if result.exit_code != Some(0) || result.failure.is_some() {
            return Err(TransactionError::Verification("Nix operation failed"));
        }
        Ok(result.stdout)
    }

    pub(super) async fn metadata_observations(
        &self,
        lock: &super::Effects,
        cache: Option<usize>,
        expected: &[(&OutputPath, &NarMetadata)],
    ) -> Result<(), TransactionError> {
        let observed = self.read_path_metadata(lock, cache, expected).await?;
        if expected.iter().any(|(path, metadata)| {
            observed[*path]
                .as_ref()
                .is_none_or(|actual| !matches_nar(actual, metadata))
        }) {
            return Err(TransactionError::Verification(
                "candidate NAR identity mismatch",
            ));
        }
        Ok(())
    }

    async fn read_path_metadata(
        &self,
        lock: &super::Effects,
        cache: Option<usize>,
        expected: &[(&OutputPath, &NarMetadata)],
    ) -> Result<BTreeMap<OutputPath, Option<nix::ObservedNar>>, TransactionError> {
        let mut observed = BTreeMap::new();
        let mut remaining = expected;
        while !remaining.is_empty() {
            let mut count = remaining.len().min(64);
            let (operation, paths) = loop {
                let paths: Vec<_> = remaining[..count]
                    .iter()
                    .map(|(path, _)| (*path).clone())
                    .collect();
                let operation = process::WorkerRequest::PathInfo {
                    cache,
                    paths: paths.iter().map(|path| path.as_str().into()).collect(),
                };
                #[cfg(test)]
                let operation = if self.fixture && cache == Some(0) {
                    process::WorkerRequest::FixturePathInfo {
                        paths: paths.iter().map(|path| path.as_str().into()).collect(),
                    }
                } else {
                    operation
                };
                if operation.fits(&self.layout.state_directory) {
                    break (operation, paths);
                }
                if count == 1 {
                    return Err(TransactionError::Verification("metadata request budget"));
                }
                count /= 2;
            };
            let bytes = self.successful_observation(lock, operation).await?;
            let batch = if cache.is_some() {
                nix::path_info(&bytes, &paths).map(|rows| {
                    rows.into_iter()
                        .map(|(path, row)| (path, Some(row)))
                        .collect()
                })
            } else {
                nix::local_path_info(&bytes, &paths)
            };
            observed.extend(
                batch.map_err(|_| TransactionError::Verification("path metadata response"))?,
            );
            remaining = &remaining[count..];
        }
        Ok(observed)
    }

    pub(super) async fn inspect_candidate_paths(
        &self,
        lock: &super::Effects,
        expected: &BTreeMap<OutputPath, NarMetadata>,
    ) -> Result<CandidatePaths, TransactionError> {
        let rows: Vec<_> = expected.iter().collect();
        let observed = self.read_path_metadata(lock, None, &rows).await?;
        let mut states = BTreeMap::new();
        let mut matching = Vec::new();
        for (path, actual) in &observed {
            let state = match actual {
                None => PathState::Missing,
                Some(nar) if matches_nar(nar, &expected[path]) => {
                    matching.push(path);
                    PathState::Valid
                }
                Some(_) => PathState::Mismatched,
            };
            states.insert(path.clone(), state);
        }
        for path in self.corrupt_paths(lock, &matching).await? {
            states.insert(path.clone(), PathState::Mismatched);
        }
        Ok(CandidatePaths(states))
    }

    async fn corrupt_paths<'a>(
        &self,
        lock: &super::Effects,
        paths: &[&'a OutputPath],
    ) -> Result<Vec<&'a OutputPath>, TransactionError> {
        let mut corrupt = Vec::new();
        let mut batches: Vec<_> = paths.chunks(64).rev().collect();
        while let Some(batch) = batches.pop() {
            let operation = process::WorkerRequest::VerifyCandidatePaths {
                paths: batch.iter().map(|path| path.as_str().into()).collect(),
            };
            if operation.fits(&self.layout.state_directory) {
                let result = self.observe(lock, operation).await?;
                match (result.exit_code, result.failure) {
                    (Some(0), None) => continue,
                    (Some(1), None) if batch.len() == 1 => {
                        corrupt.push(batch[0]);
                        continue;
                    }
                    (Some(4), None) if batch.len() == 1 => {
                        if self
                            .inspect_path(PathBuf::from(batch[0].as_str()))
                            .await?
                            .is_some()
                        {
                            return Err(TransactionError::Verification("candidate contents check"));
                        }
                        corrupt.push(batch[0]);
                        continue;
                    }
                    (Some(1 | 4 | 5), None) if batch.len() > 1 => {}
                    _ => return Err(TransactionError::Verification("candidate contents check")),
                }
            } else if batch.len() == 1 {
                return Err(TransactionError::Verification("contents request budget"));
            }
            let (left, right) = batch.split_at(batch.len() / 2);
            batches.extend([right, left]);
        }
        Ok(corrupt)
    }

    pub(super) async fn verify_candidate_contents(
        &self,
        lock: &super::Effects,
        rows: &[(&OutputPath, &NarMetadata)],
    ) -> Result<(), TransactionError> {
        self.metadata_observations(lock, None, rows).await?;
        let paths: Vec<_> = rows.iter().map(|(path, _)| *path).collect();
        if !self.corrupt_paths(lock, &paths).await?.is_empty() {
            return Err(TransactionError::Verification(
                "candidate contents mismatch",
            ));
        }
        Ok(())
    }

    pub(super) async fn recover_candidate_paths(
        &self,
        lock: &super::Effects,
        paths: &CandidatePaths,
        expected: &BTreeMap<OutputPath, NarMetadata>,
        offline: bool,
    ) -> Result<(), TransactionError> {
        for path in paths.outstanding(expected)? {
            let error = |step| TransactionError::StorePathRecovery {
                path: path.as_str().into(),
                step,
            };
            if offline {
                return Err(error("recover the store path in offline mode"));
            }
            let nar = &expected[path];
            let mut selected_cache = None;
            for witness in nar.locations() {
                let cache = cache_index(witness.cache().url())?;
                match self
                    .metadata_observations(lock, Some(cache), &[(path, nar)])
                    .await
                {
                    Ok(()) => {
                        selected_cache = Some(cache);
                        break;
                    }
                    Err(
                        error
                        @ (TransactionError::StopRequested | TransactionError::CleanupUnknown),
                    ) => {
                        return Err(error);
                    }
                    Err(_) => {}
                }
            }
            let cache = selected_cache.ok_or_else(|| error("find a signed substitute"))?;
            match paths.0[path] {
                PathState::Missing => {
                    self.successful_observation(
                        lock,
                        process::WorkerRequest::FetchCandidatePath {
                            path: path.as_str().into(),
                            cache,
                        },
                    )
                    .await
                    .map_err(|cause| cause.preserve_stop(error("fetch the signed substitute")))?;
                }
                PathState::Mismatched => {
                    let repair = |elevated| process::WorkerRequest::RepairCandidatePath {
                        path: path.as_str().into(),
                        cache,
                        elevated,
                    };
                    let result = self
                        .observe(lock, repair(false))
                        .await
                        .map_err(|cause| cause.preserve_stop(error("repair the Nix store path")))?;
                    if result.exit_code != Some(0) || result.failure.is_some() {
                        let stderr = String::from_utf8_lossy(&result.stderr);
                        if result.failure.is_some()
                            || !stderr.lines().any(|line| {
                                line.contains("operation 'repairPath' is not supported by store")
                            })
                        {
                            return Err(error("repair the Nix store path"));
                        }
                        self.successful_observation(lock, repair(true))
                            .await
                            .map_err(|cause| {
                                cause.preserve_stop(error(
                                    "repair the shared Nix store with administrator authorization",
                                ))
                            })?;
                    }
                }
                PathState::Valid => unreachable!("only outstanding store paths"),
            }
            self.verify_candidate_contents(lock, &[(path, nar)])
                .await
                .map_err(|cause| {
                    cause.preserve_stop(error("verify the recovered Nix store path"))
                })?;
        }
        Ok(())
    }

    pub(super) async fn verify_release_signatures(
        &self,
        lock: &super::Effects,
        candidate: &ParsedCandidate,
        system: &str,
    ) -> Result<(), TransactionError> {
        let selected = candidate
            .selected(system)
            .map_err(|_| TransactionError::Verification("candidate system"))?;
        let mut converted = BTreeMap::new();
        let hashes: Vec<_> = selected
            .closure()
            .values()
            .map(NarMetadata::hash)
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect();
        let mut remaining = hashes.as_slice();
        while !remaining.is_empty() {
            let mut count = remaining.len().min(64);
            let operation = loop {
                let operation = process::WorkerRequest::HashConvert {
                    hashes: remaining[..count]
                        .iter()
                        .map(|hash| (*hash).into())
                        .collect(),
                };
                if operation.fits(&self.layout.state_directory) {
                    break operation;
                }
                if count == 1 {
                    return Err(TransactionError::Verification("hash request budget"));
                }
                count /= 2;
            };
            let bytes = self.successful_observation(lock, operation).await?;
            converted.extend(
                nix::converted_hashes(&bytes, &remaining[..count])
                    .map_err(|_| TransactionError::Verification("hash conversion response"))?,
            );
            remaining = &remaining[count..];
        }
        for (path, metadata) in selected.closure() {
            for witness in metadata.locations() {
                witness
                    .verify(path, metadata, &converted[metadata.hash()])
                    .map_err(|_| TransactionError::Verification("frozen cache signature"))?;
            }
        }
        Ok(())
    }

    pub(super) async fn verify_initial_substitutes(
        &self,
        lock: &super::Effects,
        closure: &BTreeMap<OutputPath, NarMetadata>,
    ) -> Result<(), TransactionError> {
        let mut caches = BTreeMap::<usize, Vec<(&OutputPath, &NarMetadata)>>::new();
        for (path, metadata) in closure {
            for witness in metadata.locations() {
                caches
                    .entry(cache_index(witness.cache().url())?)
                    .or_default()
                    .push((path, metadata));
            }
        }
        for (cache, rows) in caches {
            self.metadata_observations(lock, Some(cache), &rows).await?;
        }
        Ok(())
    }

    pub(super) async fn verify_retention_observation(
        &self,
        lock: &super::Effects,
        candidate: &ParsedCandidate,
        system: &str,
        retained: super::resource_io::RetentionObservation,
    ) -> Result<PairIdentity, TransactionError> {
        let registered = RegisteredRoot {
            pair: retained.pair().clone(),
            root: retained.root().to_owned(),
        };
        self.verify_retained(lock, candidate, system, &registered)
            .await
    }

    pub(super) async fn verify_retained(
        &self,
        lock: &super::Effects,
        candidate: &ParsedCandidate,
        system: &str,
        retained: &RegisteredRoot,
    ) -> Result<PairIdentity, TransactionError> {
        let selected = candidate
            .selected(system)
            .map_err(|_| TransactionError::Verification("candidate system"))?;
        if selected.output("pair") != Some(&retained.pair)
            || self.inspect_link(retained.root.clone()).await?.as_deref()
                != Some(std::path::Path::new(retained.pair.as_str()))
        {
            return Err(TransactionError::Verification("retained pair identity"));
        }
        self.verify_candidate_contents(lock, &selected.closure().iter().collect::<Vec<_>>())
            .await?;
        if let Some(toolchain) = selected.output("toolchain") {
            let member = PathBuf::from(retained.pair.as_str()).join(super::toolchain::PAIR_MEMBER);
            let expected = PathBuf::from(toolchain.as_str());
            self.effects
                .filesystem(super::FilesystemJob::ResolvePairMember { member, expected })
                .await?;
        }
        for name in ["neo", "neoctl"] {
            let output = selected
                .output(name)
                .ok_or(TransactionError::Verification("pair member"))?;
            let member = PathBuf::from(retained.pair.as_str()).join("bin").join(name);
            let expected = PathBuf::from(output.as_str()).join("bin").join(name);
            self.effects
                .filesystem(super::FilesystemJob::ResolvePairMember { member, expected })
                .await?;
            let result = self
                .observe(
                    lock,
                    process::WorkerRequest::ProbeTool {
                        output: output.as_str().into(),
                        tool: if name == "neo" {
                            process::Tool::Neo
                        } else {
                            process::Tool::Neoctl
                        },
                        probe: process::Probe::Version,
                    },
                )
                .await?;
            if result.exit_code != Some(0)
                || result.stdout != format!("{name} {}\n", candidate.version()).as_bytes()
                || !result.stderr.is_empty()
            {
                return Err(TransactionError::Verification("tool version behavior"));
            }
        }
        let neoctl = selected
            .output("neoctl")
            .ok_or(TransactionError::Verification("neoctl output"))?;
        for probe in [
            process::Probe::Help,
            process::Probe::ShortHelp,
            process::Probe::UnknownFlag,
            process::Probe::Doctor,
            process::Probe::MixedHelp,
        ] {
            let valid = matches!(probe, process::Probe::Help | process::Probe::ShortHelp);
            let result = self
                .observe(
                    lock,
                    process::WorkerRequest::ProbeTool {
                        output: neoctl.as_str().into(),
                        tool: process::Tool::Neoctl,
                        probe,
                    },
                )
                .await?;
            let matches_expected = if valid {
                result.exit_code == Some(0)
                    && result.stderr.is_empty()
                    && result.stdout.starts_with(b"Usage: neoctl ")
            } else {
                result.exit_code == Some(2)
                    && result.stdout.is_empty()
                    && result.stderr == b"Invalid arguments. Run neoctl --help for usage.\n"
            };
            if !matches_expected {
                return Err(TransactionError::Verification("neoctl argument behavior"));
            }
        }
        Ok(PairIdentity {
            version: candidate.version().into(),
            output: PathBuf::from(retained.pair.as_str()),
            selection: Some(super::release::PinnedSelection {
                version: candidate.version().into(),
                candidate_id: candidate.id().into(),
            }),
        })
    }
}

fn cache_index(url: &str) -> Result<usize, TransactionError> {
    (0..)
        .map_while(|index| {
            candidate::declared_cache(index)
                .ok()
                .map(|cache| (index, cache))
        })
        .find_map(|(index, cache)| (cache.url() == url).then_some(index))
        .ok_or(TransactionError::Verification("declared cache"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recovery_orders_missing_dependencies_and_skips_paths_repaired_on_retry() {
        let files = &crate::test_fixtures::current_candidate().files;
        let core = &files["candidate.json"];
        let target = crate::identity::BuildIdentity::current().target;
        let manifest = candidate::metadata_manifest(core, target).unwrap();
        let parsed = candidate::parse(candidate::MetadataInputs {
            core,
            files: manifest
                .metadata
                .iter()
                .map(|file| (file.name.as_str(), files[&file.name].as_slice()))
                .collect(),
        })
        .unwrap();
        let system = super::super::toolchain::system_for_target(target).unwrap();
        let selected = parsed.selected(system).unwrap();
        let expected = selected.closure();
        let pair = selected.output("pair").unwrap();
        let neo = selected.output("neo").unwrap();
        let neoctl = selected.output("neoctl").unwrap();
        let mut paths = CandidatePaths(
            expected
                .keys()
                .cloned()
                .map(|path| (path, PathState::Valid))
                .collect(),
        );
        paths.0.insert(pair.clone(), PathState::Mismatched);
        paths.0.insert(neo.clone(), PathState::Missing);
        paths.0.insert(neoctl.clone(), PathState::Mismatched);
        let work = paths.outstanding(expected).unwrap();
        assert_eq!(work.len(), 3);
        assert!(work[..2].contains(&neo));
        assert!(work[..2].contains(&neoctl));
        assert_eq!(work[2], pair);

        paths.0.insert(neoctl.clone(), PathState::Valid);
        assert_eq!(paths.outstanding(expected).unwrap(), [neo, pair]);

        paths.0.insert(neo.clone(), PathState::Valid);
        paths.0.insert(pair.clone(), PathState::Valid);
        assert!(paths.outstanding(expected).unwrap().is_empty());
    }
}
