use crate::commands::watch_common;
use crate::output::OutputMode;
use crate::prereqs;
use crate::project_environment::ProjectEnvironment;
use crate::subprocess::nix;
use std::io::{self, IsTerminal};

pub async fn run(
    watch: bool,
    skip_lock_check: bool,
    output_mode: &mut OutputMode,
) -> miette::Result<()> {
    let mut plain_output = OutputMode::Ci;
    let output_mode = if !watch && !(io::stdin().is_terminal() && io::stdout().is_terminal()) {
        &mut plain_output
    } else {
        output_mode
    };
    prereqs::warn_direnv(output_mode).await;

    if !skip_lock_check {
        crate::commands::lock::check_locked_files(output_mode).await?;
    }

    if output_mode.is_ci() {
        println!("[info] Reconciling project artifacts...");
    }
    let environment = ProjectEnvironment::prepare(output_mode).await?;

    if watch {
        watch_common::run_watch("build", &environment, output_mode).await?;
    } else {
        let start = std::time::Instant::now();
        if output_mode.is_ci() {
            println!("[info] Running build...");
        }
        nix::build(&environment, output_mode).await?;
        let status = if output_mode.is_ci() { "[ok]" } else { "✓" };
        println!("{status} Build successful in {:.1}s", start.elapsed().as_secs_f64());
    }

    Ok(())
}
