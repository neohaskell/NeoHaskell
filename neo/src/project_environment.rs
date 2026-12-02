use crate::errors::NeoError;
use crate::output::OutputMode;
use crate::reconcile::ProjectLock;
use fs2::FileExt;
use std::fs::{self, File, OpenOptions};
use std::io;
use std::os::unix::fs::symlink;
use std::path::{Component, Path, PathBuf};
use std::process::Stdio;
use tokio::process::Command;

const GENERATION_PREFIX: &str = "generation-";
const SHELL: &str = "dev-shell";
const PLAN: &str = "package-plan";

pub(crate) struct ProjectEnvironment {
    current: PathBuf,
    generation: PathBuf,
    shell: PathBuf,
    lease: File,
}

impl ProjectEnvironment {
    pub(crate) async fn prepare(output_mode: &OutputMode) -> miette::Result<Self> {
        let project = std::env::current_dir()
            .map_err(|error| NeoError::io_at("reading the project directory", ".", error))?;
        let state = project.join(".neo");
        create_directory(&state).map_err(|error| {
            NeoError::io_at("opening the project state directory", &state, error)
        })?;
        let lock = ProjectLock::acquire(&project).await?;
        lock.reconcile(&project).await?;
        crate::project_toolchain::prepare().await?;

        let roots = state.join("nix");
        let current = roots.join("current");
        create_directory(&roots).map_err(|error| {
            NeoError::io_at("creating the environment directory", &roots, error)
        })?;
        retire_generations(&roots, &current);

        if output_mode.is_ci() {
            println!("[info] Preparing the project Nix environment...");
        }
        // Nix's indirect roots record these absolute paths. Publish an alias to the
        // directory without moving the links that Nix registered inside it.
        let staged = tempfile::Builder::new()
            .prefix(GENERATION_PREFIX)
            .tempdir_in(&roots)
            .map_err(|error| {
                NeoError::io_at("staging the project environment in", &roots, error)
            })?;
        prepare_root(
            "retaining the project package plan",
            &["build", ".#neo-project-plan", "--out-link"],
            &staged.path().join(PLAN),
        )
        .await?;
        prepare_root(
            "retaining the project development shell",
            &["print-dev-env", "--json", "--profile"],
            &staged.path().join(SHELL),
        )
        .await?;

        for name in [SHELL, PLAN] {
            let alias = state.join(name);
            let target = Path::new("nix/current").join(name);
            if fs::read_link(&alias).as_ref().ok() != Some(&target) {
                symlink(target, &alias).map_err(|error| {
                    NeoError::io_at("linking the retained environment at", alias, error)
                })?;
            }
        }

        let shell = resolve_root(staged.path(), SHELL)?;
        resolve_root(staged.path(), PLAN)?;

        let selected = Self::lease(current, staged.path().to_owned(), shell)?;
        let pointer = staged.path().join("publish");
        symlink(staged.path().file_name().unwrap(), &pointer)
            .and_then(|()| fs::rename(&pointer, &selected.current))
            .map_err(|error| {
                NeoError::io_at(
                    "publishing the retained environment at",
                    &selected.current,
                    error,
                )
            })?;
        let _ = staged.keep();
        retire_generations(&roots, &selected.current);
        Ok(selected)
    }

    fn lease(current: PathBuf, generation: PathBuf, shell: PathBuf) -> miette::Result<Self> {
        let lock = generation.join("lease");
        let lease = OpenOptions::new()
            .create(true)
            .truncate(false)
            .read(true)
            .write(true)
            .open(&lock)
            .and_then(|file| {
                FileExt::lock_shared(&file)?;
                Ok(file)
            })
            .map_err(|error| NeoError::io_at("leasing the retained environment at", lock, error))?;
        Ok(Self {
            current,
            generation,
            shell,
            lease,
        })
    }

    pub(crate) fn command(&self) -> Command {
        let mut command = Command::new("nix");
        command
            .arg("develop")
            .arg(&self.shell)
            .args(["--inputs-from", ".", "--command"]);
        command
    }
}

impl Drop for ProjectEnvironment {
    fn drop(&mut self) {
        let _ = FileExt::unlock(&self.lease);
        if current_generation(&self.current).as_ref() != Some(&self.generation) {
            retire_generation(&self.generation);
        }
    }
}

fn resolve_root(generation: &Path, name: &str) -> miette::Result<PathBuf> {
    let root = generation.join(name);
    fs::read_link(&root)
        .and_then(|target| {
            if name == SHELL {
                fs::read_link(generation.join(target))
            } else {
                Ok(target)
            }
        })
        .map_err(|error| NeoError::io_at("resolving the Nix root at", root, error).into())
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

fn retire_generation(generation: &Path) {
    let result = OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(generation.join("lease"))
        .and_then(|lease| {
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

async fn prepare_root(operation: &str, args: &[&str], link: &Path) -> miette::Result<()> {
    let status = Command::new("nix")
        .args(args)
        .arg(link)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .kill_on_drop(true)
        .status()
        .await
        .map_err(|error| NeoError::io_at(operation, link, error))?;
    if !status.success() {
        return Err(NeoError::SubprocessFailed {
            operation: operation.to_owned(),
            cause: format!("Nix exited with {status}"),
            fix: "Resolve the Nix error above and retry.".to_owned(),
        }
        .into());
    }
    Ok(())
}
