use crate::errors::NeoError;
use crate::output::OutputMode;
use crate::reconcile::ProjectLock;
use crate::reconcile::source::{FrameworkSource, FullSha};
use fs2::FileExt;
use miette::IntoDiagnostic;
use percent_encoding::{NON_ALPHANUMERIC, utf8_percent_encode};
use serde::{Deserialize, Serialize};
use std::fs::{self, File, OpenOptions};
use std::io;
use std::os::fd::AsRawFd;
use std::os::unix::fs::symlink;
use std::os::unix::process::CommandExt;
use std::path::{Component, Path, PathBuf};
use std::process::Stdio;
use tokio::process::Command;

const GENERATION_PREFIX: &str = "generation-";
const SHELL: &str = "dev-shell";
const PLAN: &str = "package-plan";
const NIXPKGS: &str = "nixpkgs";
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
                    ".neo" ".direnv" ".idea" "dist" "dist-newstyle" "uploads"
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
struct StoreInfo {
    url: String,
}

#[derive(Deserialize, Serialize, PartialEq, Eq)]
struct EnvironmentInputs {
    project: PathBuf,
    source: String,
    system: String,
    store: String,
}

pub(crate) enum ProjectEnvironment {
    Retained(RetainedEnvironment),
    ConsumerCi(String),
}

pub(crate) struct RetainedEnvironment {
    current: PathBuf,
    generation: PathBuf,
    shell: PathBuf,
    nixpkgs: PathBuf,
    lease: Option<File>,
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

        if cfg!(target_os = "linux") && output_mode.is_ci()
            && let Some(expected) = std::env::var_os("NEO_CI_CONSUMER_SHA")
        {
            let sha = FullSha::parse(&expected.to_string_lossy())?;
            let source = FrameworkSource::resolve(sha.as_str()).await?;
            let url = source
                .nix_source_url()
                .filter(|_| source.pin() == sha.as_str())
                .ok_or_else(|| miette::miette!("Expected local framework checkout at {sha}"))?;
            let snapshot = snapshot(&project, false, None).await?;
            run_nix(
                "locking the consumer flake",
                Command::new("nix")
                    .args(["flake", "lock", &snapshot, "--output-lock-file", "flake.lock"]),
            )
            .await?;
            return Ok(Self::ConsumerCi(format!("{url}#consumer")));
        }
        RetainedEnvironment::prepare(project, state, output_mode)
            .await
            .map(Self::Retained)
    }

    pub(crate) fn command(&self) -> miette::Result<Command> {
        match self {
            Self::Retained(environment) => environment.command(),
            Self::ConsumerCi(shell) => {
                let mut command = Command::new("nix");
                command.args(["develop", "--no-update-lock-file", shell, "--command"]);
                Ok(command)
            }
        }
    }
}

impl RetainedEnvironment {
    async fn prepare(
        project: PathBuf,
        state: PathBuf,
        output_mode: &OutputMode,
    ) -> miette::Result<Self> {
        let roots = state.join("nix");
        let current = roots.join("current");
        create_directory(&roots).map_err(|error| {
            NeoError::io_at("creating the environment directory", &roots, error)
        })?;
        retire_generations(&roots, &current);

        let git_checkout = gix::discover(&project).is_ok();
        let source = snapshot(&project, git_checkout, None).await?;
        let mut inputs = EnvironmentInputs {
            project,
            source,
            system: nix_output(
                "determining the Nix system",
                &[
                    "eval",
                    "--impure",
                    "--raw",
                    "--expr",
                    "builtins.currentSystem",
                ],
            )
            .await?,
            store: serde_json::from_str::<StoreInfo>(
                &nix_output("identifying the Nix store", &["store", "info", "--json"]).await?,
            )
            .into_diagnostic()?
            .url,
        };
        if let Some(active) = current_generation(&current) {
            if let Some(environment) = Self::reuse(&current, &active, &inputs).await? {
                link_environment(&state)?;
                return Ok(environment);
            }
        }

        if output_mode.is_ci() {
            println!("[info] Preparing the project Nix environment...");
        }
        let mut lock_flake = Command::new("nix");
        lock_flake.args(["flake", "lock"]);
        if git_checkout {
            lock_flake.arg(".");
        } else {
            lock_flake
                .args([&inputs.source, "--output-lock-file"])
                .arg(inputs.project.join("flake.lock"));
        }
        run_nix("locking the project flake", &mut lock_flake).await?;

        // Nix's indirect roots record these absolute paths. Publish an alias to the
        // directory without moving the links that Nix registered inside it.
        let staged = tempfile::Builder::new()
            .prefix(GENERATION_PREFIX)
            .tempdir_in(&roots)
            .map_err(|error| {
                NeoError::io_at("staging the project environment in", &roots, error)
            })?;
        let stage = staged.path();
        let source_root = stage.join("project-source");
        inputs.source = snapshot(&inputs.project, git_checkout, Some(&source_root)).await?;
        let flake = &inputs.source;
        crate::project_toolchain::prepare(flake).await?;
        let plan = format!("{flake}#neo-project-plan");
        let nixpkgs_attr = format!("{flake}#.neoShellNixpkgs.{}", inputs.system);
        run_nix(
            "retaining the project package plan",
            Command::new("nix")
                .args(["build", &plan, "--out-link"])
                .arg(stage.join(PLAN)),
        )
        .await?;
        run_nix(
            "retaining the project development shell",
            Command::new("nix")
                .args(["print-dev-env", flake, "--json", "--profile"])
                .arg(stage.join(SHELL)),
        )
        .await?;
        let nixpkgs = nix_output(
            "selecting Nixpkgs for the retained shell",
            &["eval", "--raw", &nixpkgs_attr],
        )
        .await?;
        retain_store_path(
            "retaining Nixpkgs for the development shell",
            &stage.join(NIXPKGS),
            &nixpkgs,
        )
        .await?;
        fs::remove_file(&source_root).map_err(|error| {
            NeoError::io_at("releasing the staging flake source at", source_root, error)
        })?;
        let inputs_file = stage.join("inputs.json");
        let json = serde_json::to_vec(&inputs).into_diagnostic()?;
        fs::write(&inputs_file, json).map_err(|error| {
            NeoError::io_at(
                "recording the project environment inputs at",
                inputs_file,
                error,
            )
        })?;
        link_environment(&state)?;

        let selected = Self::lease(&current, stage)?;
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

    async fn reuse(
        current: &Path,
        active: &Path,
        inputs: &EnvironmentInputs,
    ) -> miette::Result<Option<Self>> {
        let cached = fs::read(active.join("inputs.json"))
            .ok()
            .and_then(|bytes| serde_json::from_slice::<EnvironmentInputs>(&bytes).ok());
        if cached.as_ref() != Some(inputs) {
            return Ok(None);
        }
        let (Ok(shell), Ok(plan), Ok(nixpkgs)) = (
            shell_path(active),
            fs::read_link(active.join(PLAN)),
            fs::read_link(active.join(NIXPKGS)),
        ) else {
            return Ok(None);
        };
        let status = Command::new("nix")
            .arg("path-info")
            .args([&shell, &plan, &nixpkgs])
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .kill_on_drop(true)
            .status()
            .await
            .map_err(|error| {
                NeoError::io_at("checking the retained Nix roots at", active, error)
            })?;
        if status.success() {
            return Self::lease(current, active).map(Some);
        }
        Ok(None)
    }

    fn lease(current: &Path, generation: &Path) -> miette::Result<Self> {
        let lease = generation_lock(generation)
            .and_then(|file| {
                FileExt::lock_shared(&file)?;
                Ok(file)
            })
            .map_err(|error| {
                NeoError::io_at("leasing the retained environment at", generation, error)
            })?;
        let shell = shell_path(generation)
            .map_err(|error| NeoError::io_at("reading the retained shell at", generation, error))?;
        let nixpkgs = fs::read_link(generation.join(NIXPKGS)).map_err(|error| {
            NeoError::io_at("reading the retained Nixpkgs at", generation, error)
        })?;
        Ok(Self {
            current: current.to_owned(),
            generation: generation.to_owned(),
            shell,
            nixpkgs,
            lease: Some(lease),
        })
    }

    pub(crate) fn command(&self) -> miette::Result<Command> {
        let mut command = Command::new("nix");
        command
            .arg("develop")
            .arg(&self.shell)
            .args(["--override-flake", "nixpkgs"])
            .arg(format!("path:{}", self.nixpkgs.display()))
            .arg("--command");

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

fn shell_path(generation: &Path) -> io::Result<PathBuf> {
    let profile = fs::read_link(generation.join(SHELL))?;
    fs::read_link(generation.join(profile))
}

fn link_environment(state: &Path) -> miette::Result<()> {
    for name in [SHELL, PLAN] {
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

async fn nix_output(operation: &str, args: &[&str]) -> miette::Result<String> {
    capture_nix(operation, Command::new("nix").args(args)).await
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
