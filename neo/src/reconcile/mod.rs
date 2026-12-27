use minijinja::Environment;
use crate::config::NeoConfig;
use crate::errors::NeoError;
use fs2::FileExt;
use std::fs::{self, OpenOptions};
use std::io::{self, Write};
use std::path::Path;

pub mod cabal;
pub mod cabal_project;
pub mod dep_spec;
pub mod flake;
pub mod guidance;
pub mod modules;
pub mod resolve;
pub mod source;
pub mod test_suite;

#[derive(PartialEq, Eq)]
pub(crate) enum ProjectArtifacts {
    ExistingHaskellNix,
    Generated,
}

pub(crate) struct ProjectLock {
    _file: std::fs::File,
}

impl ProjectLock {
    pub(crate) async fn acquire(project_dir: &Path) -> miette::Result<Self> {
        let lock_dir = project_dir.join(".neo");
        fs::create_dir_all(&lock_dir)
            .map_err(|error| NeoError::io_at("creating the project state directory at", &lock_dir, error))?;
        let lock_path = lock_dir.join("project.lock");
        let file = OpenOptions::new()
            .create(true)
            .read(true)
            .write(true)
            .open(&lock_path)
            .map_err(|error| NeoError::io_at("opening the project reconciliation lock at", &lock_path, error))?;
        let display_path = lock_path.clone();
        tokio::task::spawn_blocking(move || {
            FileExt::lock_exclusive(&file).map_err(|error| {
                NeoError::io_at("acquiring the project reconciliation lock at", &display_path, error)
            })?;
            Ok(Self { _file: file })
        })
        .await
        .map_err(|error| miette::miette!("waiting for the project reconciliation lock failed: {error}"))?
    }

    pub(crate) async fn reconcile(&self, project_dir: &Path) -> miette::Result<ProjectArtifacts> {
        let config = NeoConfig::load(project_dir.join("neo.json"))?;
        run_locked(project_dir, &config, false).await
    }
}

fn atomic_write(path: &Path, content: &[u8]) -> std::io::Result<()> {
    let parent = path.parent().unwrap_or_else(|| Path::new("."));
    fs::create_dir_all(parent)?;
    let mut temp = tempfile::NamedTempFile::new_in(parent)?;
    temp.write_all(content)?;
    temp.as_file().sync_all()?;
    temp.persist(path).map_err(|error| error.error)?;
    if let Ok(directory) = std::fs::File::open(parent) {
        let _ = directory.sync_all();
    }
    Ok(())
}

fn write_generated_manifest(path: &Path, content: &[u8]) -> std::io::Result<()> {
    if fs::symlink_metadata(path)
        .is_ok_and(|metadata| metadata.is_file() && metadata.len() == content.len() as u64)
        && fs::read(path).is_ok_and(|existing| existing == content)
    {
        return Ok(());
    }
    atomic_write(path, content)
}

pub async fn run_project<P: AsRef<Path>>(project_dir: P) -> miette::Result<()> {
    let project_dir = project_dir.as_ref();
    let lock = ProjectLock::acquire(project_dir).await?;
    require_generated(lock.reconcile(project_dir).await?)
}

pub async fn retry_guidance<P: AsRef<Path>>(project_dir: P) -> miette::Result<()> {
    let project_dir = project_dir.as_ref();
    let _lock = ProjectLock::acquire(project_dir).await?;
    let config_path = project_dir.join("neo.json");
    let config = NeoConfig::load(&config_path)?;
    require_generated(run_locked(project_dir, &config, true).await?)
}

fn require_generated(artifacts: ProjectArtifacts) -> miette::Result<()> {
    if artifacts == ProjectArtifacts::ExistingHaskellNix {
        miette::bail!(
            "This project uses existing Haskell.nix and Cabal manifests. Change neo-version in neo.json to a framework revision that supports the new project shell before regenerating."
        );
    }
    Ok(())
}

fn locked_haskell_nix(project: &Path, framework_version: &str) -> miette::Result<bool> {
    let Ok(pin) = source::FullSha::parse(framework_version) else {
        return Ok(false);
    };
    if !project.join("flake.nix").is_file() {
        return Ok(false);
    }
    let path = project.join("flake.lock");
    let bytes = match fs::read(&path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(false),
        Err(error) => {
            return Err(NeoError::io_at("reading the project flake lock at", path, error).into());
        }
    };
    let lock: serde_json::Value = serde_json::from_slice(&bytes)
        .map_err(|error| miette::miette!("Could not read {}: {error}", path.display()))?;
    let Some(root) = lock["root"].as_str() else {
        return Ok(false);
    };
    let inputs = &lock["nodes"][root]["inputs"];
    let Some(framework) = inputs["neohaskell"].as_str() else {
        return Ok(false);
    };
    Ok(inputs["haskellNix"].is_string()
        && lock["nodes"][framework]["locked"]["rev"].as_str() == Some(pin.as_str()))
}

async fn run_locked(
    project_dir: &Path,
    config: &NeoConfig,
    explicit_retry: bool,
) -> miette::Result<ProjectArtifacts> {
    if locked_haskell_nix(project_dir, &config.neo_version)? {
        if std::env::var_os("NEO_NEOHASKELL_SOURCE").is_some_and(|value| !value.is_empty()) {
            miette::bail!(
                "This project uses a locked Haskell.nix shell. Unset NEO_NEOHASKELL_SOURCE to use its existing manifests, or change neo-version in neo.json to a framework revision that supports the new project shell."
            );
        }
        return Ok(ProjectArtifacts::ExistingHaskellNix);
    }

    let source = source::FrameworkSource::resolve(&config.neo_version).await?;
    let guidance_plan = guidance::begin(project_dir, &source, explicit_retry)?;
    let mut env = Environment::new();

    env.add_template(
        "project.cabal",
        include_str!("../../assets/templates/project.cabal.j2"),
    )
    .map_err(|e| NeoError::TemplateError { template: "project.cabal".to_string(), reason: e.to_string() })?;
    env.add_template(
        "cabal.project",
        include_str!("../../assets/templates/cabal.project.j2"),
    )
    .map_err(|e| NeoError::TemplateError { template: "cabal.project".to_string(), reason: e.to_string() })?;

    let resolved = resolve::resolve(config, source.clone()).await?;
    let modules = modules::discover(project_dir.join("src"));

    // Testing is built in by default: every project has a `test-suite` so `neo test`
    // is always available. Guarantee the hspec-discover driver (`tests/Spec.hs`) so
    // `main-is: Spec.hs` always resolves, then list every sibling spec as other-modules.
    test_suite::ensure_driver(project_dir)?;
    let test_modules = test_suite::other_modules(project_dir);

    cabal::generate(project_dir, &env, &resolved, &modules, &test_modules)?;
    flake::generate(project_dir, &resolved)?;
    cabal_project::generate(project_dir, &env, &resolved)?;

    if let Some(warning) = guidance::finish(project_dir, &source, guidance_plan, explicit_retry).await {
        println!("[warn] {warning}");
        if explicit_retry {
            return Err(miette::miette!("framework guidance retrieval did not complete"));
        }
    }

    Ok(ProjectArtifacts::Generated)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::tempdir;
    use crate::config::NeoConfig;

    fn fixture_config() -> NeoConfig {
        NeoConfig {
            name: "my-project".to_string(),
            version: "0.1.0".to_string(),
            neo_version: "main".to_string(),
            description: Some("A test project".to_string()),
            author: Some("Neo".to_string()),
            license: "Apache-2.0".to_string(),
            kind: crate::config::ProjectKind::Executable,
            dependencies: [
                ("hackage:text".to_string(), "^2.0.0".to_string()),
                ("my-git-lib".to_string(), "git:host/g.git#main".to_string()),
                ("aeson".to_string(), "^2.1.0".to_string()),
            ]
            .into_iter()
            .collect(),
            source_path: None,
            source_content: None,
        }
    }

    fn write_config(project_dir: &Path, config: &NeoConfig) {
        fs::write(project_dir.join("neo.json"), serde_json::to_vec(config).unwrap()).unwrap();
    }

    #[tokio::test]
    async fn test_reconcile_full() {
        let dir = tempdir().unwrap();
        let project_dir = dir.path();

        fs::create_dir_all(project_dir.join("src")).unwrap();
        fs::write(project_dir.join("src/Main.hs"), "").unwrap();
        fs::write(project_dir.join("src/Lib.hs"), "").unwrap();

        let mut config = fixture_config();
        config.neo_version = "0123456789012345678901234567890123456789".to_string();
        write_config(project_dir, &config);

        unsafe { std::env::set_var("NEO_SKIP_NETWORK", "1"); }
        run_project(project_dir).await.unwrap();

        assert!(project_dir.join("my-project.cabal").exists());
        assert!(project_dir.join("flake.nix").exists());
        assert!(project_dir.join("cabal.project").exists());

        let cabal_content = fs::read_to_string(project_dir.join("my-project.cabal")).unwrap();
        assert!(cabal_content.contains("name: my-project"));
        assert!(cabal_content.contains("Lib"));
        // hackage:text with ^2.0.0 → cabal: text >=2.0.0 && <3.0.0
        assert!(
            cabal_content.contains("text >=2.0.0 && <3.0.0"),
            "expected translated hackage constraint, got: {}", cabal_content,
        );

        let cabal_project = fs::read_to_string(project_dir.join("cabal.project")).unwrap();
        // git: dep should appear as a source-repository-package stanza
        assert!(cabal_project.contains("location: https://host/g.git"), "got: {}", cabal_project);
        assert!(cabal_project.contains("tag: main"));
        // Bare neopackages dep (NEO_SKIP_NETWORK → stub) also routes to git stanza
        assert!(cabal_project.contains("https://example.invalid/aeson.git"));

        let flake_content = fs::read_to_string(project_dir.join("flake.nix")).unwrap();
        assert!(flake_content.contains("description = \"A test project\""));
        assert!(flake_content.contains(&config.neo_version));
        assert!(!cabal_project.contains(&config.neo_version));
        let active = fs::read_to_string(project_dir.join(".neo/agent-guidance/active.md")).unwrap();
        assert!(active.contains("status: unavailable"));
        assert!(active.contains(&config.neo_version));
        assert!(active.contains("neo guidance retry"));
    }

    #[tokio::test]
    async fn test_reconcile_emits_test_suite_and_ensures_driver() {
        let dir = tempdir().unwrap();
        let project_dir = dir.path();

        fs::create_dir_all(project_dir.join("src")).unwrap();
        fs::write(project_dir.join("src/App.hs"), "").unwrap();
        // A `tests/` with a spec but NO driver yet — reconcile must write the driver.
        fs::create_dir_all(project_dir.join("tests")).unwrap();
        fs::write(project_dir.join("tests/ExampleSpec.hs"), "").unwrap();

        let config = fixture_config();
        write_config(project_dir, &config);
        unsafe { std::env::set_var("NEO_SKIP_NETWORK", "1"); }
        run_project(project_dir).await.unwrap();

        // hspec-discover driver was created.
        let driver = project_dir.join("tests/Spec.hs");
        assert!(driver.exists(), "reconcile must create the tests/Spec.hs driver");
        assert!(fs::read_to_string(&driver).unwrap().contains("hspec-discover"));

        // Generated cabal carries the test-suite with the discovered spec.
        let cabal = fs::read_to_string(project_dir.join("my-project.cabal")).unwrap();
        assert!(cabal.contains("test-suite my-project-test"), "got:\n{}", cabal);
        assert!(cabal.contains("main-is: Spec.hs"), "got:\n{}", cabal);
        assert!(cabal.contains("ExampleSpec"), "got:\n{}", cabal);
    }

    #[tokio::test]
    async fn test_reconcile_always_provides_test_suite_even_without_test_dir() {
        // Testing is built in by default: a project with no `tests/` at all still gets
        // the driver, the test-suite stanza, and `tests: True` — so `neo test` works.
        let dir = tempdir().unwrap();
        let project_dir = dir.path();

        fs::create_dir_all(project_dir.join("src")).unwrap();
        fs::write(project_dir.join("src/App.hs"), "").unwrap();

        let config = fixture_config();
        write_config(project_dir, &config);
        unsafe { std::env::set_var("NEO_SKIP_NETWORK", "1"); }
        run_project(project_dir).await.unwrap();

        assert!(
            project_dir.join("tests/Spec.hs").exists(),
            "reconcile must create the hspec-discover driver even without a pre-existing tests/"
        );
        let cabal = fs::read_to_string(project_dir.join("my-project.cabal")).unwrap();
        assert!(cabal.contains("test-suite my-project-test"), "got:\n{}", cabal);
        let cabal_project = fs::read_to_string(project_dir.join("cabal.project")).unwrap();
        assert!(
            cabal_project.contains("package my-project") && cabal_project.contains("tests: True"),
            "cabal.project must enable tests:\n{}",
            cabal_project
        );
    }

    #[tokio::test]
    async fn test_reconcile_idempotent() {
        let dir = tempdir().unwrap();
        let project_dir = dir.path();

        fs::create_dir_all(project_dir.join("src")).unwrap();
        fs::write(project_dir.join("src/Main.hs"), "").unwrap();

        let config = fixture_config();
        write_config(project_dir, &config);
        unsafe { std::env::set_var("NEO_SKIP_NETWORK", "1"); }

        run_project(project_dir).await.unwrap();
        let artifacts = ["my-project.cabal", "cabal.project", "flake.nix", "tests/Spec.hs"];
        for name in artifacts {
            fs::File::open(project_dir.join(name)).unwrap()
                .set_modified(std::time::UNIX_EPOCH + std::time::Duration::from_secs(60)).unwrap();
        }
        let observe = |name| {
            let path = project_dir.join(name);
            let bytes = fs::read(&path).unwrap();
            let modified = fs::metadata(path).unwrap().modified().unwrap();
            (bytes, modified)
        };
        let before = artifacts.map(observe);

        run_project(project_dir).await.unwrap();

        assert_eq!(artifacts.map(observe), before);
    }

    #[tokio::test]
    async fn queued_reconcile_reads_config_after_acquiring_project_lock() {
        let dir = tempdir().unwrap();
        let project_dir = dir.path();
        fs::create_dir_all(project_dir.join("src")).unwrap();
        fs::write(project_dir.join("src/Main.hs"), "").unwrap();
        write_config(project_dir, &fixture_config());
        unsafe { std::env::set_var("NEO_SKIP_NETWORK", "1"); }

        let held_lock = ProjectLock::acquire(project_dir).await.unwrap();
        let requested_project = project_dir.to_path_buf();
        let waiting = tokio::spawn(async move { run_project(requested_project).await });
        tokio::time::sleep(std::time::Duration::from_millis(100)).await;

        let mut latest = fixture_config();
        latest.name = "latest-project".to_string();
        write_config(project_dir, &latest);
        drop(held_lock);
        waiting.await.unwrap().unwrap();

        assert!(project_dir.join("latest-project.cabal").exists());
        assert!(!project_dir.join("my-project.cabal").exists());
    }
}
