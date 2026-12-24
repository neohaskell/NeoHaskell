# Configure Nix for NeoHaskell

Set up a working multi-user Nix installation before you run the NeoHaskell
release installer. The NeoHaskell Cachix cache provides the tools. The IOG and official Nix caches provide prebuilt dependencies. If you need Nix itself, follow the
[official Nix installation instructions](https://nix.dev/install-nix.html).

On Windows, use a WSL2 distribution with systemd enabled. Follow the Linux
multi-user Nix instructions inside that distribution.
[Enable systemd in WSL2](https://learn.microsoft.com/en-us/windows/wsl/systemd/)

The release installer includes the prebuilt development toolchain on Apple Silicon, Linux ARM64, and Linux x86-64. Run `neo update` to install it for an existing managed installation. Projects with the same toolchain pin reuse it after Nix garbage collection. A project can still need to download or build its own dependencies.

`neo build`, `neo run`, and `neo test` reuse the project's Nix shell through `.neo/dev-shell` and `.neo/env-cache.sh`. Neo refreshes the shell when `flake.nix` or `flake.lock` changes. To release their Nix garbage-collection roots, stop the project's running Neo commands and remove `.neo/nix`. Neo recreates the roots the next time it prepares the project.

## Run the installer as your ordinary user

Run the release installer with your usual account. If the caches are already
configured, installation proceeds without administrator access. When the
installer recognizes the configuration owner, it shows the changes
and the required daemon restart. Review the affected file and settings before
authorizing the change. Restarting the daemon can interrupt other Nix work.

Interactive setup can prompt for your sudo password. With `--yes`, the
installer uses an existing sudo credential or a passwordless rule. If your
administrator requires a fresh password for every command, use the manual
setup below.

## Upgrade an older CLI

`neo update` updates the installed `neo` and `neoctl` commands and their toolchain. It leaves project files and framework pins alone.

Clients through 0.20.3 can reject a release because the new starter no longer lists framework Git tags. Once that release is available, rerun the official installer as your usual user. It verifies the current release and replaces the managed commands in place, even if you skipped versions.

```sh
curl -fsSL https://neohaskell.org/install | sh
neo --version
neoctl --version
```

Check that both versions match the release. Use `neo update` for later upgrades. To restore the saved pair, run `neo update --rollback`.

## Resume an interrupted update

Run `neo update` again. The updater checks the selected release and fetches
or repairs the paths that still need work. If the shared store needs repair,
the interactive installer tells you what it will change and asks for
administrator access when it runs the repair.

If your installed `neo` still exits at verification, download the native
installer for your platform from a release with update recovery. Save it as
`neo-installer` and run it as your ordinary user. Replace `VERSION` with the
version you want to finish installing.
[NeoHaskell releases](https://github.com/neohaskell/NeoHaskell/releases)

```sh
chmod +x ./neo-installer
./neo-installer update --version VERSION
```

## Configure an administrator-managed daemon

If the installer cannot identify the configuration owner, ask the administrator
to add the missing settings below and reload the daemon. The installed
`neo build`, `neo run`, and `neo test` commands use `nix develop`, which
requires the `nix-command` and `flakes` features.

Keep existing features, caches, and keys, including the default Nix cache. Keep signature checking enabled and leave
`trusted-users` at its existing setting. [Nix binary cache guide](https://nix.dev/guides/recipes/add-binary-cache.html)

```ini
extra-experimental-features = nix-command flakes
extra-substituters = https://neohaskell.cachix.org https://cache.iog.io https://cache.nixos.org
extra-trusted-public-keys = neohaskell.cachix.org-1:mo2cLaGbwqbrxs9xhqKK8jeNsn3osi7t6XoAmxSZssc= hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ= cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY=
```

Use the configuration source that manages your daemon.

- **Standard multi-user Nix.** Add the settings to the system
  `/etc/nix/nix.conf`. On WSL2, do this inside the distribution where you’ll
  run NeoHaskell. On systemd, restart the daemon with
  `sudo systemctl restart nix-daemon.service`. On macOS, restart the machine
  to load the new configuration.
- **Determinate Nix.** Add the settings to `/etc/nix/nix.custom.conf`. Restart
  the Determinate daemon using the instructions for your platform. If a
  declarative module manages the file, apply the changes through that module.
  [Determinate configuration](https://docs.determinate.systems/determinate-nix/#configuring-determinate-nix),
  [Determinate daemon restart](https://docs.determinate.systems/guides/migrate-to-flakehub-cache/)
- **NixOS or nix-darwin managing Nix.** Add the lists below to `nix.settings`
  in the system configuration. Apply your changes with your usual `nixos-rebuild switch` or
  `darwin-rebuild switch` command. The Determinate nix-darwin module uses
  `determinateNix.customSettings` in place of `nix.settings`.
  [NixOS cache configuration](https://nix.dev/guides/recipes/add-binary-cache.html#nixos),
  [nix-darwin options](https://nix-darwin.github.io/nix-darwin/manual/),
  [Determinate nix-darwin guide](https://docs.determinate.systems/guides/nix-darwin/)

```nix
nix.settings = {
	extra-experimental-features = [ "nix-command" "flakes" ];
	extra-substituters = [
		"https://neohaskell.cachix.org"
		"https://cache.iog.io"
		"https://cache.nixos.org"
	];
	extra-trusted-public-keys = [
		"neohaskell.cachix.org-1:mo2cLaGbwqbrxs9xhqKK8jeNsn3osi7t6XoAmxSZssc="
		"hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
		"cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
	];
};
```

## Check daemon access from your account

Open a new shell as the user who will run NeoHaskell and run the check without
`sudo`.

```sh
nix --extra-experimental-features nix-command store info --store daemon --offline --json
```

If the command reports a daemon connection or permissions error, ask the
administrator to check that the daemon is running and that your account can
connect. A successful response confirms daemon access. The release installation
checks whether the daemon can obtain the selected packages. If the installer
reports a cache or signature error, check the cache URLs and public keys in
the system configuration and confirm that the daemon has loaded the changes.

## Keep an existing project on its original framework

Projects created by the 0.20.3 release can keep using their locked Haskell.nix shell. With the original `neo-version`, `neo build`, `neo test` and `neo run` use the project's existing Cabal files. They still need the old shell dependencies. Changes to `neo.json` dependencies do not regenerate those files in this mode. While the old pin is selected, Neo stops before overwriting manifests on `neo generate` or `neo guidance retry`. Unset `NEO_NEOHASKELL_SOURCE` to use the locked shell.

To switch to precompiled packages, first save your changes and move any custom dependency selections from `nix/hix.nix` into `neo.json`. Set `neo-version` to a revision with the split framework packages, such as `53849361b53bf819ffe910164b311cc7f9fb4989`. Run `neo generate`, review the generated files, then run `neo build` and `neo test`.

## Use the generated project

The generated shells support x86-64 Linux, ARM64 Linux, and Apple silicon.
Use a framework revision that provides the split packages and `mkNeoProject`.
The flake reads the generated package list from `neo.json` settings.
It no longer loads custom `nix/hix.nix` overrides.

`neo build`, `neo test`, and `neo run` use the
`ci` shell. It supplies GHC 9.10.3, the framework libraries, and the packages
selected in `neo.json`. Both shells include `pkg-config`, libpq and zlib.
Run `nix develop` or `nix develop .#dev` for the language server,
HLint, Fourmolu, and Hoogle.

Add `"hackage:nh-integration-video": "*"` under `dependencies` in `neo.json`
and run `neo build` to make the video library and FFmpeg available. Remove
the dependency and rebuild to drop FFmpeg if no other package needs it.

The generated `cabal.project` uses installed framework libraries. Run
standalone Cabal commands inside the project shell, for example
`nix develop .#ci --command cabal build all`. Cabal reads the project's
freeze and local settings as usual. Use `neo build` and `neo test` for
Git or file dependencies. Direct Nix app builds and checks cannot read
those source selections from `cabal.project`.
