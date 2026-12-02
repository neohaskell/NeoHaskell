import { readdir, readFile, writeFile } from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const examples = fileURLToPath(new URL('../public/examples/guides/', import.meta.url));
const bundles = ['owned-orders', 'inspect-caller', 'receipts', 'mcp-shop', 'cli-shop', 'display-stock'];

async function sources(directory) {
  const entries = await readdir(directory, { withFileTypes: true });
  const files = [];
  for (const entry of entries.sort((a, b) => a.name.localeCompare(b.name, 'en'))) {
    const location = path.join(directory, entry.name);
    if (entry.isDirectory()) files.push(...await sources(location));
    else if (entry.name.endsWith('.hs')) files.push(location);
  }
  return files;
}

for (const name of bundles) {
  const directory = path.join(examples, name);
  let patch = '';
  for (const location of await sources(directory)) {
    const relative = path.relative(directory, location).split(path.sep).join('/');
    const source = await readFile(location, 'utf8');
    if (!source.endsWith('\n')) throw new Error(`${location} must end with a newline`);
    const lines = source.slice(0, -1).split('\n');
    patch += `diff --git a/${relative} b/${relative}\nnew file mode 100644\n--- /dev/null\n+++ b/${relative}\n@@ -0,0 +1,${lines.length} @@\n`;
    patch += lines.map(line => `+${line}\n`).join('');
  }
  await writeFile(path.join(examples, `${name}.patch`), patch);
}
