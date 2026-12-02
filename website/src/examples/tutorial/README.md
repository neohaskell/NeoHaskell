# Tutorial examples

The numbered patches are the authored inputs for the English mug-shop tutorial. Apply them in order to an empty directory. `00-counter.patch` supplies the complete Counter starter and pins the framework to `414602b9510a92dfac647bc68d6afadfb594502c`.

Run `node scripts/prepare-tutorial-examples.mjs` from the website root to check every patch against the preceding stage and create the public downloads, complete stage snapshots, and final source. The website development and build entrypoints run that command. Generated files under `public/examples/tutorial/` do not belong in version control.

Each lesson imports its patch directly for the expandable source view. Edit the patch here, then regenerate the public files. The generator checks that later stages preserve every file under `src/Starter/`.

`tests/Spec.hs` registers the starter and tutorial tests explicitly. Every patch that adds a spec updates that entrypoint. Counter's original decision and replay checks remain registered throughout the tutorial.
