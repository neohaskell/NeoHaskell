use minijinja::{context, Environment};
use crate::reconcile::resolve::{ResolvedConfig, DependencySource};
use crate::errors::NeoError;

use std::path::Path;

pub fn generate<P: AsRef<Path>>(
    project_dir: P,
    env: &Environment,
    config: &ResolvedConfig,
    has_basics: Option<bool>,
) -> miette::Result<()> {
    let template = env.get_template("cabal.project")
        .map_err(|e| NeoError::TemplateError { template: "cabal.project".to_string(), reason: e.to_string() })?;

    let mut git_dependencies = Vec::new();
    let mut file_dependencies = Vec::new();

    for dep in &config.dependencies {
        match &dep.source {
            DependencySource::Git { url, rev } => {
                git_dependencies.push(context! { url => url, rev => rev });
            }
            DependencySource::File(path) => {
                file_dependencies.push(context! { path => path });
            }
            _ => {}
        }
    }

    let rendered = template.render(context! {
        git_dependencies => git_dependencies,
        file_dependencies => file_dependencies,
        has_basics => has_basics.unwrap_or(false),
        known_package_layout => has_basics.is_some(),
        neo_sha => config.framework_source.pin(),
        neohaskell_git_url => config.framework_source.git_url(),
        neohaskell_commit => config.framework_source.pin(),
        name => config.name,
    }).map_err(|e| NeoError::TemplateError { template: "cabal.project".to_string(), reason: e.to_string() })?;

    let out_path = project_dir.as_ref().join("cabal.project");
    super::write_generated_manifest(&out_path, rendered.as_bytes())
        .map_err(|e| NeoError::io_at("writing generated `cabal.project` at", &out_path, e))?;

    Ok(())
}

pub async fn has_basics(project_dir: &Path, source: &super::source::FrameworkSource) -> miette::Result<Option<bool>> {
    use super::source::FrameworkOrigin;

    const MANIFEST: &str = "foundation/basics/nhbasics.cabal";
    let Some(origin) = source.origin() else {
        return Ok(None);
    };
    if let FrameworkOrigin::LocalGit { root } = origin {
        let output = std::process::Command::new("git")
            .current_dir(root)
            .args(["ls-tree", "--name-only", source.pin(), "--", MANIFEST])
            .output()
            .map_err(|error| NeoError::io_at("checking the framework package at", root, error))?;
        if !output.status.success() {
            return Err(miette::miette!(
                "checking the framework package at {}: {}",
                root.display(),
                String::from_utf8_lossy(&output.stderr).trim(),
            ));
        }
        return Ok(Some(!output.stdout.is_empty()));
    }

    if let Some(includes_basics) = crate::network::starter_includes_basics(source.pin()) {
        return Ok(Some(includes_basics));
    }

    let marker = format!("-- Framework package layout at {}: ", source.pin());
    if let Ok(project) = std::fs::read_to_string(project_dir.join("cabal.project")) {
        match project.lines().find_map(|line| line.strip_prefix(&marker)) {
            Some("with basics") => return Ok(Some(true)),
            Some("without basics") => return Ok(Some(false)),
            _ => {}
        }
    }
    if std::env::var_os("NEO_SKIP_NETWORK").is_some() {
        return Ok(None);
    }

    let url = format!("https://raw.githubusercontent.com/neohaskell/NeoHaskell/{}/{MANIFEST}", source.pin());
    let response = reqwest::Client::new()
        .head(&url)
        .timeout(std::time::Duration::from_secs(30))
        .send()
        .await;
    Ok(match response.map(|response| response.status()) {
        Ok(reqwest::StatusCode::OK) => Some(true),
        Ok(reqwest::StatusCode::NOT_FOUND) => Some(false),
        _ => None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::tempdir;
    use crate::reconcile::resolve::{ResolvedConfig, ResolvedDependency, DependencySource};

    fn rc(deps: Vec<ResolvedDependency>) -> ResolvedConfig {
        ResolvedConfig {
            name: "p".to_string(),
            version: "0.1.0".to_string(),
            framework_source: crate::reconcile::source::FrameworkSource::OfflinePlaceholder,
            description: None,
            author: None,
            license: "MIT".to_string(),
            kind: crate::config::ProjectKind::Executable,
            dependencies: deps,
        }
    }

    fn stanza_env() -> Environment<'static> {
        // Mimics the real template structure enough to assert stanzas + packages lines.
        let mut env = Environment::new();
        env.add_template(
            "cabal.project",
            "packages:\n  *.cabal\nsha: {{ neo_sha }}\n{% for dep in git_dependencies %}source-repository-package\n    type: git\n    location: {{ dep.url }}\n    tag: {{ dep.rev }}\n{% endfor %}{% for dep in file_dependencies %}packages: {{ dep.path }}\n{% endfor %}package {{ name }}\n  tests: True\n",
        )
        .unwrap();
        env
    }

    #[test]
    fn cabal_project_emits_git_source_repo_package() {
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let config = rc(vec![ResolvedDependency {
            name: "g".to_string(),
            source: DependencySource::Git {
                url: "https://github.com/user/repo".to_string(),
                rev: "v1".to_string(),
            },
        }]);
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(content.contains("source-repository-package"));
        assert!(content.contains("location: https://github.com/user/repo"));
        assert!(content.contains("tag: v1"));
    }

    #[test]
    fn cabal_project_emits_file_packages() {
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let config = rc(vec![ResolvedDependency {
            name: "f".to_string(),
            source: DependencySource::File("../sibling".to_string()),
        }]);
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(content.contains("packages: ../sibling"), "got: {}", content);
    }

    #[test]
    fn cabal_project_emits_neopackages_as_git() {
        // NeoPackages-resolved deps reach this point as DependencySource::Git with the
        // registry's repo URL and the version's SHA — same template path as `git:` deps.
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let config = rc(vec![ResolvedDependency {
            name: "neopkg".to_string(),
            source: DependencySource::Git {
                url: "https://github.com/NeoHaskell/neopkg.git".to_string(),
                rev: "abc123def".to_string(),
            },
        }]);
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(content.contains("location: https://github.com/NeoHaskell/neopkg.git"));
        assert!(content.contains("tag: abc123def"));
    }

    #[test]
    fn cabal_project_omits_hackage_deps() {
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let config = rc(vec![
            ResolvedDependency {
                name: "hackage-only".to_string(),
                source: DependencySource::Hackage(">=1.0".to_string()),
            },
            ResolvedDependency {
                name: "git-only".to_string(),
                source: DependencySource::Git {
                    url: "u".to_string(),
                    rev: "r".to_string(),
                },
            },
        ]);
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(!content.contains("hackage-only"), "hackage dep leaked into cabal.project: {}", content);
        assert!(content.contains("location: u"));
    }

    #[test]
    fn cabal_project_multiple_git_stanzas() {
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let config = rc(vec![
            ResolvedDependency {
                name: "a".to_string(),
                source: DependencySource::Git { url: "url-a".to_string(), rev: "r-a".to_string() },
            },
            ResolvedDependency {
                name: "b".to_string(),
                source: DependencySource::Git { url: "url-b".to_string(), rev: "r-b".to_string() },
            },
            ResolvedDependency {
                name: "c".to_string(),
                source: DependencySource::Git { url: "url-c".to_string(), rev: "r-c".to_string() },
            },
        ]);
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert_eq!(content.matches("source-repository-package").count(), 3);
    }

    #[test]
    fn cabal_project_only_neo_pinned_when_no_deps() {
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let config = rc(vec![]);
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(content.contains("sha: deadbeef"));
        assert!(!content.contains("source-repository-package"));
        // Testing is built in by default → the per-package tests stanza is always present.
        assert!(content.contains("tests: True"), "missing tests stanza:\n{}", content);
    }

    #[test]
    fn cabal_project_uses_the_typed_local_framework_source() {
        let dir = tempdir().unwrap();
        let mut env = Environment::new();
        env.add_template(
            "cabal.project",
            "sha: {{ neo_sha }}\nframework-location: {{ neohaskell_git_url }}\nframework-tag: {{ neohaskell_commit }}\n",
        )
        .unwrap();
        let mut config = rc(vec![]);
        let sha = "0123456789012345678901234567890123456789";
        config.framework_source = crate::reconcile::source::FrameworkSource::Commit {
            sha: crate::reconcile::source::FullSha::parse(sha).unwrap(),
            origin: crate::reconcile::source::FrameworkOrigin::LocalGit {
                root: std::path::PathBuf::from("/work/Neo Haskell"),
            },
        };

        generate(dir.path(), &env, &config, None).unwrap();

        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(content.contains(&format!("sha: {sha}")));
        assert!(content.contains("location: file:///work/Neo%20Haskell"));
        assert!(content.contains(&format!("tag: {sha}")));
    }

    #[tokio::test]
    async fn cabal_project_caches_basics_only_for_the_resolved_revision() {
        use crate::reconcile::source::{FrameworkOrigin, FrameworkSource, FullSha};

        let dir = tempdir().unwrap();
        let mut env = Environment::new();
        env.add_template("cabal.project", include_str!("../../assets/templates/cabal.project.j2"))
            .unwrap();
        let mut config = rc(vec![]);
        let project_path = dir.path().join("cabal.project");

        for (sha, includes_basics) in [("a".repeat(40), true), ("b".repeat(40), false)] {
            config.framework_source = FrameworkSource::Commit {
                sha: FullSha::parse(&sha).unwrap(),
                origin: FrameworkOrigin::Upstream,
            };
            generate(dir.path(), &env, &config, Some(includes_basics)).unwrap();
            let project = fs::read_to_string(&project_path).unwrap();
            assert_eq!(project.contains("subdir: core foundation/basics"), includes_basics);
            assert!(project.lines().filter(|line| line.starts_with("  tag: "))
                .all(|line| line.trim_start() == format!("tag: {sha}")));
            assert_eq!(
                has_basics(dir.path(), &config.framework_source).await.unwrap(),
                Some(includes_basics),
            );
        }
    }

    #[test]
    fn cabal_project_always_enables_tests_for_app_package() {
        // `package <name>\n tests: True` makes the (haskell.nix) plan include the
        // app's test-suite; scoped to the app, not the source-repo-package deps.
        let dir = tempdir().unwrap();
        let env = stanza_env();
        let mut config = rc(vec![]);
        config.name = "my-app".to_string();
        generate(dir.path(), &env, &config, None).unwrap();
        let content = fs::read_to_string(dir.path().join("cabal.project")).unwrap();
        assert!(content.contains("package my-app"), "missing per-package stanza:\n{}", content);
        assert!(content.contains("tests: True"), "missing tests: True:\n{}", content);
    }
}
