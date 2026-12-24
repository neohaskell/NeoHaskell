use crate::errors::NeoError;
use crate::output::OutputMode;
use crate::reconcile::{ProjectArtifacts, ProjectLock};
use fs2::FileExt;
use miette::IntoDiagnostic;
use percent_encoding::{NON_ALPHANUMERIC, utf8_percent_encode};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::fs::{self, File, OpenOptions};
use std::io;
use std::os::fd::AsRawFd;
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::{PermissionsExt, symlink};
use std::os::unix::process::CommandExt;
use std::path::{Component, Path, PathBuf};
use std::process::Stdio;
use tokio::process::Command;

const GENERATION_PREFIX: &str = "generation-";
const SHELL: &str = "dev-shell";
const ENVIRONMENT: &str = "env-cache.sh";
const LOCAL_FRAMEWORK_SOURCE: &str = "framework-source";
const EXPORTED_ENVIRONMENT: &str = r#"
    eval "$1" >&2 || exit
    unset HOME PWD OLDPWD SHLVL TERM TEMP TEMPDIR TMP TMPDIR NIX_BUILD_TOP
    set -o posix
    export -p
"#;
const ENTER_ENVIRONMENT: &str = r#"
    source "$1" || exit
    shift
    exec "$@"
"#;
const DIRECTORY_SNAPSHOT: &str = r#"
    let root = builtins.getEnv "NEO_NIX_PROJECT_DIR";
    in builtins.path {
        path = /. + root;
        name = "source";
        filter = path: type:
            let name = baseNameOf path;
            in toString path == root || (
                !builtins.elem name [ ".env" ".DS_Store" ]
                && builtins.match "result(-.*)?|.*[.]swp|.*~" name == null
                && (type != "directory" || !builtins.elem name [
                    ".git" ".neo" ".direnv" ".idea" "dist" "dist-newstyle" "uploads"
                ])
            );
    }
"#;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct FlakeSnapshot {
    store_path: String,
    original: Option<FlakeReference>,
}

#[derive(Deserialize)]
struct FlakeReference {
    dir: Option<String>,
}

#[derive(Deserialize)]
struct ShellEnvironment {
    variables: BTreeMap<String, ShellVariable>,
}

#[derive(Deserialize)]
struct ShellVariable {
    #[serde(rename = "type")]
    kind: String,
    #[serde(default)]
    value: serde_json::Value,
}

#[derive(Deserialize, Serialize, PartialEq, Eq)]
struct EnvironmentInputs {
    project: PathBuf,
    flake: [u8; 32],
    configuration: [u8; 32],
    local_source: Option<String>,
    nix_context: [u8; 32],
}

#[derive(Deserialize, Serialize)]
struct CachedEnvironment {
    inputs: EnvironmentInputs,
    bash: PathBuf,
    script_digest: [u8; 32],
}

struct LocalFrameworkSnapshot {
    flake: String,
    stage: tempfile::TempDir,
}

pub(crate) enum ProjectEnvironment {
    LockedHaskellNix(PathBuf),
    Retained(RetainedEnvironment),
}

pub(crate) struct RetainedEnvironment {
    current: PathBuf,
    generation: PathBuf,
    bash: PathBuf,
    lease: Option<File>,
}

impl ProjectEnvironment {
    pub(crate) async fn prepare(output_mode: &OutputMode) -> miette::Result<Self> {
        let project = std::env::current_dir()
            .map_err(|error| NeoError::io_at("reading the project directory", ".", error))?;
        Self::prepare_in(project, output_mode).await
    }

    async fn prepare_in(project: PathBuf, output_mode: &OutputMode) -> miette::Result<Self> {
        let state = project.join(".neo");
        create_directory(&state).map_err(|error| {
            NeoError::io_at("opening the project state directory", &state, error)
        })?;
        let lock = ProjectLock::acquire(&project).await?;
        let observed_flake = flake_digest(&project)?;
        if lock.reconcile(&project).await? == ProjectArtifacts::ExistingHaskellNix {
            crate::prereqs::require_nix().await?;
            println!("[info] Using existing Haskell.nix and Cabal manifests.");
            return Ok(Self::LockedHaskellNix(project));
        }

        RetainedEnvironment::prepare(project, state, observed_flake, output_mode)
            .await
            .map(Self::Retained)
    }

    pub(crate) fn uses_existing_manifests(&self) -> bool {
        matches!(self, Self::LockedHaskellNix(_))
    }

    pub(crate) fn cabal_command(&self, arguments: &[&str]) -> miette::Result<Command> {
        let mut command = self.command()?;
        if self.uses_existing_manifests() {
            // Some older shells select a separate Cabal project for prebuilt packages.
            command
                .env_remove("NEO_CABAL_PROJECT")
                .env_remove("BASH_ENV")
                .args([
                    "bash",
                    "-c",
                    r#"exec cabal "$@" ${NEO_CABAL_PROJECT:+--project-file="$NEO_CABAL_PROJECT"}"#,
                    "cabal",
                ]);
        } else {
            command.arg("cabal");
        }
        command.args(arguments);
        Ok(command)
    }

    pub(crate) fn command(&self) -> miette::Result<Command> {
        match self {
            Self::LockedHaskellNix(project) => {
                let mut command = Command::new("nix");
                command.current_dir(project).args([
                    "develop",
                    "--no-update-lock-file",
                    ".",
                    "--command",
                ]);
                Ok(command)
            }
            Self::Retained(environment) => environment.command(),
        }
    }
}

impl RetainedEnvironment {
    async fn prepare(
        project: PathBuf,
        state: PathBuf,
        observed_flake: [u8; 32],
        output_mode: &OutputMode,
    ) -> miette::Result<Self> {
        let generated_flake = flake_digest(&project)?;

        let roots = state.join("nix");
        let current = roots.join("current");
        create_directory(&roots).map_err(|error| {
            NeoError::io_at("creating the environment directory", &roots, error)
        })?;
        retire_generations(&roots, &current);

        let local_source = local_framework_snapshot(&roots).await?;
        let mut inputs = EnvironmentInputs {
            flake: generated_flake,
            configuration: Sha256::digest(read_file(&project.join("neo.json"))?).into(),
            nix_context: nix_context(),
            local_source: local_source.as_ref().map(|snapshot| snapshot.flake.clone()),
            project,
        };
        if observed_flake == generated_flake {
            if let Some(active) = current_generation(&current) {
                if let Some(environment) = Self::reuse(&current, &active, &inputs)? {
                    link_environment(&state)?;
                    return Ok(environment);
                }
            }
        }

        if output_mode.is_ci() {
            println!("[info] Preparing the project Nix environment...");
        }
        crate::prereqs::require_nix().await?;
        let git_checkout = gix::discover(&inputs.project).is_ok();
        if inputs.local_source.is_none() {
            let mut lock_flake = Command::new("nix");
            lock_flake.args(["flake", "lock"]);
            if git_checkout {
                lock_flake.arg(".");
            } else {
                let source = snapshot(&inputs.project, false, None).await?;
                lock_flake
                    .args([&source, "--output-lock-file"])
                    .arg(inputs.project.join("flake.lock"));
            }
            run_nix("locking the project flake", &mut lock_flake).await?;
        }
        inputs.flake = flake_digest(&inputs.project)?;

        // Nix's indirect roots record these absolute paths. Publish an alias to the
        // directory without moving the links that Nix registered inside it.
        let staged = match local_source {
            Some(snapshot) => snapshot.stage,
            None => stage_generation(&roots)?,
        };
        let stage = staged.path();
        let source_root = stage.join("project-source");
        let flake = snapshot(&inputs.project, git_checkout, Some(&source_root)).await?;
        crate::project_toolchain::prepare(&flake, inputs.local_source.is_some()).await?;
        let mut nix = Command::new("nix");
        nix.args([
            "print-dev-env",
            &format!("{flake}#ci"),
            "--json",
            "--profile",
        ])
        .arg(stage.join(SHELL));
        if let Some(source) = &inputs.local_source {
            nix.args([
                "--override-input",
                "neohaskell",
                source,
                "--no-write-lock-file",
            ]);
        }
        let json = capture_nix("retaining the project development shell", &mut nix).await?;
        release_source_root(&source_root)?;
        if inputs.local_source.is_some() {
            release_source_root(&stage.join(LOCAL_FRAMEWORK_SOURCE))?;
        }
        let (bash, script_digest) = cache_shell(stage, &json).await?;
        let cache = CachedEnvironment {
            inputs,
            bash,
            script_digest,
        };
        let inputs_file = stage.join("inputs.json");
        let json = serde_json::to_vec(&cache).into_diagnostic()?;
        fs::write(&inputs_file, json).map_err(|error| {
            NeoError::io_at(
                "recording the project environment inputs at",
                inputs_file,
                error,
            )
        })?;
        link_environment(&state)?;

        let selected = Self::lease(&current, stage, cache.bash)?;
        let pointer = stage.join("publish");
        symlink(stage.file_name().unwrap(), &pointer)
            .and_then(|()| fs::rename(&pointer, &current))
            .map_err(|error| {
                NeoError::io_at("publishing the retained environment at", &current, error)
            })?;
        let _ = staged.keep();
        retire_generations(&roots, &current);
        Ok(selected)
    }

    fn reuse(
        current: &Path,
        active: &Path,
        inputs: &EnvironmentInputs,
    ) -> miette::Result<Option<Self>> {
        let cached = read_file(&active.join("inputs.json"))
            .ok()
            .and_then(|bytes| serde_json::from_slice::<CachedEnvironment>(&bytes).ok());
        let Some(cache) = cached.filter(|cache| {
            cache.inputs == *inputs
                && cache.bash.is_file()
                && active.join(SHELL).is_file()
                && script_matches(&active.join(ENVIRONMENT), cache.script_digest)
        }) else {
            return Ok(None);
        };
        Self::lease(current, active, cache.bash).map(Some)
    }

    fn lease(current: &Path, generation: &Path, bash: PathBuf) -> miette::Result<Self> {
        let lease = generation_lock(generation)
            .and_then(|file| {
                FileExt::lock_shared(&file)?;
                Ok(file)
            })
            .map_err(|error| {
                NeoError::io_at("leasing the retained environment at", generation, error)
            })?;
        Ok(Self {
            current: current.to_owned(),
            generation: generation.to_owned(),
            bash,
            lease: Some(lease),
        })
    }

    fn command(&self) -> miette::Result<Command> {
        let mut command = Command::new(&self.bash);
        command
            .env_remove("BASH_ENV")
            .args(["--noprofile", "--norc", "-c", ENTER_ENVIRONMENT, "neo"])
            .arg(self.generation.join(ENVIRONMENT));

        // The child must keep the flock even if Neo exits before it does.
        let lease = self.lease.as_ref().unwrap().try_clone().map_err(|error| {
            NeoError::io_at(
                "sharing the retained environment lease at",
                &self.generation,
                error,
            )
        })?;
        unsafe {
            command.as_std_mut().pre_exec(move || {
                if libc::fcntl(lease.as_raw_fd(), libc::F_SETFD, 0) == -1 {
                    return Err(io::Error::last_os_error());
                }
                Ok(())
            });
        }
        Ok(command)
    }
}

impl Drop for RetainedEnvironment {
    fn drop(&mut self) {
        drop(self.lease.take());
        if current_generation(&self.current).as_ref() != Some(&self.generation) {
            retire_generation(&self.generation);
        }
    }
}

fn link_environment(state: &Path) -> miette::Result<()> {
    for name in [SHELL, ENVIRONMENT] {
        let alias = state.join(name);
        let target = Path::new("nix/current").join(name);
        if fs::read_link(&alias).as_ref().ok() != Some(&target) {
            symlink(target, &alias).map_err(|error| {
                NeoError::io_at("linking the retained environment at", alias, error)
            })?;
        }
    }
    Ok(())
}

fn current_generation(current: &Path) -> Option<PathBuf> {
    let target = fs::read_link(current).ok()?;
    let mut parts = target.components();
    match (parts.next(), parts.next()) {
        (Some(Component::Normal(name)), None)
            if name.to_string_lossy().starts_with(GENERATION_PREFIX) =>
        {
            Some(current.with_file_name(name))
        }
        _ => None,
    }
}

fn create_directory(path: &Path) -> io::Result<()> {
    match fs::create_dir(path) {
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {
            if fs::symlink_metadata(path)?.is_dir() {
                Ok(())
            } else {
                Err(error)
            }
        }
        result => result,
    }
}

fn stage_generation(roots: &Path) -> miette::Result<tempfile::TempDir> {
    tempfile::Builder::new()
        .prefix(GENERATION_PREFIX)
        .tempdir_in(roots)
        .map_err(|error| NeoError::io_at("staging the project environment in", roots, error).into())
}

fn retire_generations(roots: &Path, current: &Path) {
    let active = current_generation(current);
    if let Ok(entries) = fs::read_dir(roots) {
        for entry in entries.flatten() {
            if entry
                .file_name()
                .to_string_lossy()
                .starts_with(GENERATION_PREFIX)
                && entry.file_type().is_ok_and(|kind| kind.is_dir())
                && active.as_ref() != Some(&entry.path())
            {
                retire_generation(&entry.path());
            }
        }
    }
}

fn generation_lock(generation: &Path) -> io::Result<File> {
    OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(generation.join("lease"))
}

fn retire_generation(generation: &Path) {
    let result = generation_lock(generation).and_then(|lease| {
        FileExt::try_lock_exclusive(&lease)?;
        fs::remove_dir_all(generation)
    });
    if let Err(error) = result {
        if !matches!(
            error.kind(),
            io::ErrorKind::NotFound | io::ErrorKind::WouldBlock
        ) {
            eprintln!("[warn] Could not retire {}: {error}", generation.display());
        }
    }
}

async fn snapshot(
    project: &Path,
    git_checkout: bool,
    link: Option<&Path>,
) -> miette::Result<String> {
    let operation = "reading the project's local flake source";
    let mut command = Command::new("nix");
    if !git_checkout {
        let path = capture_nix(
            operation,
            command
                .args(["eval", "--impure", "--raw", "--expr", DIRECTORY_SNAPSHOT])
                .env("NEO_NIX_PROJECT_DIR", project),
        )
        .await?;
        if let Some(link) = link {
            retain_store_path("retaining the project flake source", link, &path).await?;
        }
        return Ok(format!("path:{path}"));
    }

    command.args(["flake", "prefetch", "--json", "."]);
    if let Some(link) = link {
        command.arg("--out-link").arg(link);
    }
    let json = capture_nix(operation, &mut command).await?;
    let snapshot: FlakeSnapshot = serde_json::from_str(&json).into_diagnostic()?;
    let mut source = format!("path:{}", snapshot.store_path);
    if let Some(dir) = snapshot.original.and_then(|reference| reference.dir) {
        source.push_str("?dir=");
        source.push_str(&utf8_percent_encode(&dir, NON_ALPHANUMERIC).to_string());
    }
    Ok(source)
}

fn read_file(path: &Path) -> miette::Result<Vec<u8>> {
    fs::read(path).map_err(|error| NeoError::io_at("reading", path, error).into())
}

fn flake_digest(project: &Path) -> miette::Result<[u8; 32]> {
    let mut digest = Sha256::new();
    for name in ["flake.nix", "flake.lock"] {
        let path = project.join(name);
        match fs::read(&path) {
            Ok(bytes) => {
                digest.update([1]);
                digest_field(&mut digest, &bytes);
            }
            Err(error) if error.kind() == io::ErrorKind::NotFound => digest.update([0]),
            Err(error) => return Err(NeoError::io_at("reading", path, error).into()),
        }
    }
    Ok(digest.finalize().into())
}

fn digest_field(digest: &mut Sha256, bytes: &[u8]) {
    digest.update((bytes.len() as u64).to_le_bytes());
    digest.update(bytes);
}

fn nix_context() -> [u8; 32] {
    let mut digest = Sha256::new();
    digest.update(b"neo-ci-shell-v2");
    for value in [std::env::consts::ARCH, std::env::consts::OS] {
        digest_field(&mut digest, value.as_bytes());
    }
    for variable in ["NIX_CONFIG", "NIX_REMOTE", "NIX_PATH"] {
        let value = std::env::var_os(variable).unwrap_or_default();
        digest_field(&mut digest, value.as_os_str().as_bytes());
    }
    digest.finalize().into()
}

async fn local_framework_snapshot(roots: &Path) -> miette::Result<Option<LocalFrameworkSnapshot>> {
    let Some(root) = std::env::var_os("NEO_NEOHASKELL_SOURCE").filter(|value| !value.is_empty())
    else {
        return Ok(None);
    };
    let root = PathBuf::from(root);
    let root = fs::canonicalize(&root)
        .map_err(|error| NeoError::io_at("resolving NEO_NEOHASKELL_SOURCE at", &root, error))?;
    let file_url = reqwest::Url::from_file_path(&root)
        .map_err(|()| miette::miette!("Invalid NeoHaskell source path: {}", root.display()))?;
    let url = format!("git+{file_url}");
    let stage = stage_generation(roots)?;
    let json = capture_nix(
        "reading the local NeoHaskell checkout",
        Command::new("nix")
            .args(["flake", "prefetch", "--json", &url, "--out-link"])
            .arg(stage.path().join(LOCAL_FRAMEWORK_SOURCE)),
    )
    .await?;
    let snapshot: FlakeSnapshot = serde_json::from_str(&json).into_diagnostic()?;
    Ok(Some(LocalFrameworkSnapshot {
        flake: format!("path:{}", snapshot.store_path),
        stage,
    }))
}

fn release_source_root(link: &Path) -> miette::Result<()> {
    fs::remove_file(link).map_err(|error| {
        NeoError::io_at("releasing the staging flake source at", link, error).into()
    })
}

fn script_matches(path: &Path, expected: [u8; 32]) -> bool {
    fs::symlink_metadata(path).is_ok_and(|metadata| metadata.is_file())
        && fs::read(path).is_ok_and(|bytes| Sha256::digest(bytes)[..] == expected)
}

async fn cache_shell(stage: &Path, json: &str) -> miette::Result<(PathBuf, [u8; 32])> {
    let environment: ShellEnvironment = serde_json::from_str(json).into_diagnostic()?;
    let value = |name| {
        environment
            .variables
            .get(name)
            .and_then(|var| var.value.as_str())
    };
    let bash = value("SHELL")
        .map(PathBuf::from)
        .filter(|path| path.is_absolute() && path.is_file())
        .ok_or_else(|| {
            miette::miette!("The project development shell did not provide an executable Bash.")
        })?;
    let hook = value("shellHook").unwrap_or_default();
    let exports = environment.variables.iter().filter_map(|(name, variable)| {
        let ambient = matches!(
            name.as_str(),
            "HOME"
                | "PWD"
                | "OLDPWD"
                | "SHLVL"
                | "TERM"
                | "TEMP"
                | "TEMPDIR"
                | "TMP"
                | "TMPDIR"
                | "NIX_BUILD_TOP"
                | "NIX_ENFORCE_PURITY"
                | "NIX_LOG_FD"
                | "TZ"
                | "BASH_ENV"
                | "ENV"
                | "shellHook"
        );
        (variable.kind == "exported" && !ambient)
            .then(|| variable.value.as_str().map(|value| (name, value)))
            .flatten()
    });
    let output = capture_nix(
        "reading the exported project environment",
        Command::new(&bash).env_clear().envs(exports).args([
            "--noprofile",
            "--norc",
            "-c",
            EXPORTED_ENVIRONMENT,
            "neo",
            hook,
        ]),
    )
    .await?;
    let script = format!(
        r#"neo_previous_path=${{PATH-}}
neo_previous_data_dirs=${{XDG_DATA_DIRS-}}
{output}
export PATH="${{PATH}}${{neo_previous_path:+:$neo_previous_path}}"
if [ -n "${{XDG_DATA_DIRS-}}" ]; then
    export XDG_DATA_DIRS="${{XDG_DATA_DIRS}}${{neo_previous_data_dirs:+:$neo_previous_data_dirs}}"
fi
unset neo_previous_path neo_previous_data_dirs
"#
    );
    let path = stage.join(ENVIRONMENT);
    fs::write(&path, &script)
        .and_then(|()| fs::set_permissions(&path, fs::Permissions::from_mode(0o600)))
        .map_err(|error| NeoError::io_at("caching the project environment in", path, error))?;
    Ok((bash, Sha256::digest(script).into()))
}

async fn retain_store_path(operation: &str, link: &Path, path: &str) -> miette::Result<()> {
    run_nix(
        operation,
        Command::new("nix-store")
            .args(["--realise", "--add-root"])
            .arg(link)
            .arg(path),
    )
    .await
}

async fn capture_nix(operation: &str, command: &mut Command) -> miette::Result<String> {
    let output = command
        .stdin(Stdio::null())
        .stderr(Stdio::inherit())
        .kill_on_drop(true)
        .output()
        .await
        .map_err(|error| nix_error(operation, error))?;
    if !output.status.success() {
        return Err(nix_error(operation, output.status));
    }
    Ok(String::from_utf8_lossy(&output.stdout).trim().to_owned())
}

async fn run_nix(operation: &str, command: &mut Command) -> miette::Result<()> {
    let status = command
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .kill_on_drop(true)
        .status()
        .await
        .map_err(|error| nix_error(operation, error))?;
    if !status.success() {
        return Err(nix_error(operation, status));
    }
    Ok(())
}

fn nix_error(operation: &str, cause: impl std::fmt::Display) -> miette::Report {
    NeoError::SubprocessFailed {
        operation: operation.to_owned(),
        cause: cause.to_string(),
        fix: "Resolve the Nix error above and retry.".to_owned(),
    }
    .into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn locked_haskell_nix_commands_preserve_existing_manifests() {
        let project = tempfile::tempdir().unwrap();
        let path = project.path();
        let pin = "c0621f99b90760e8c7733284312b0fa814a06a3e";
        let config = format!(r#"{{"name":"legacy","version":"0.1.0","neo-version":"{pin}"}}"#);
        let lock = serde_json::json!({
            "root": "root",
            "version": 7,
            "nodes": {
                "root": {"inputs": {"haskellNix": "haskellNix", "neohaskell": "framework"}},
                "framework": {"flake": false, "locked": {"rev": pin}}
            }
        });
        let lock = lock.to_string();
        let files = [
            ("neo.json", config.as_str()),
            (
                "flake.nix",
                "{ inputs.haskellNix.url = \"github:input-output-hk/haskell.nix\"; }",
            ),
            ("flake.lock", lock.as_str()),
            ("cabal.project", "packages: .\n"),
            ("legacy.cabal", "name: legacy\n"),
        ];
        let mut modified_times = Vec::new();
        for (name, contents) in files {
            fs::write(path.join(name), contents).unwrap();
            modified_times.push(fs::metadata(path.join(name)).unwrap().modified().unwrap());
        }

        let environment = ProjectEnvironment::prepare_in(path.to_owned(), &OutputMode::Ci)
            .await
            .unwrap();
        assert!(environment.uses_existing_manifests());
        for action in ["build", "test", "run"] {
            let command = environment.cabal_command(&[action, "all"]).unwrap();
            let command = command.as_std();
            assert_eq!(command.get_program(), "nix");
            assert_eq!(command.get_current_dir(), Some(path));
            let args = command.get_args().collect::<Vec<_>>();
            assert_eq!(
                &args[..4],
                ["develop", "--no-update-lock-file", ".", "--command"]
            );
            assert_eq!(&args[args.len() - 2..], [action, "all"]);
        }
        for error in [
            crate::reconcile::run_project(path).await.unwrap_err(),
            crate::reconcile::retry_guidance(path).await.unwrap_err(),
        ] {
            assert!(error.to_string().contains("Change neo-version in neo.json"));
        }
        for ((name, contents), modified) in files.into_iter().zip(modified_times) {
            assert_eq!(fs::read_to_string(path.join(name)).unwrap(), contents);
            assert_eq!(
                fs::metadata(path.join(name)).unwrap().modified().unwrap(),
                modified
            );
        }
    }
}
