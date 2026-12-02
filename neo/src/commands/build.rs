use crate::project_environment::ProjectEnvironment;
use crate::output::OutputMode;
use crate::prereqs;
use crate::subprocess::nix;
use crate::commands::watch_common;
use miette::IntoDiagnostic;

pub async fn run(watch: bool, skip_lock_check: bool, output_mode: &mut OutputMode) -> miette::Result<()> {
    prereqs::require_nix().await?;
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
        let duration = start.elapsed();
        
        if output_mode.is_ci() {
            println!("[ok] Build successful in {:.1}s", duration.as_secs_f64());
        } else {
            let theme = crate::theme::Theme::neo();
            let mut terminal = ratatui::Terminal::with_options(
                ratatui::backend::CrosstermBackend::new(std::io::stdout()),
                ratatui::TerminalOptions { viewport: ratatui::Viewport::Inline(13) }
            ).into_diagnostic()?;
            let msg = format!("Build successful in {:.1}s", duration.as_secs_f64());
            crate::tui::success::SuccessDisplay::show_one_shot(&theme, &msg, &mut terminal).await?;
        }
    }
    
    Ok(())
}
