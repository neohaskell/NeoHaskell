import { execFileSync } from 'node:child_process';
import { cp, mkdir, mkdtemp, readdir, readFile, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const input = path.join(root, 'src/examples/tutorial');
const output = path.join(root, 'public/examples/tutorial');
const work = await mkdtemp(path.join(tmpdir(), 'neo-tutorial-stages-'));
const patches = (await readdir(input)).filter((name) => /^\d{2}-.+\.patch$/.test(name)).sort();
const snapshots = [];

try {
  await rm(output, { recursive: true, force: true });
  await mkdir(output, { recursive: true });
  let counterFiles;
  for (const patch of patches) {
    const source = path.join(input, patch);
    execFileSync('git', ['apply', '--check', source], { cwd: work, stdio: 'pipe' });
    execFileSync('git', ['apply', source], { cwd: work, stdio: 'pipe' });
    await cp(source, path.join(output, patch));
    const stage = patch.slice(0, -6);
    await cp(work, path.join(output, 'stages', stage), { recursive: true });
    snapshots.push({ stage, patch, source: `stages/${stage}/` });
    if (!counterFiles) counterFiles = await filesUnder(path.join(work, 'src/Starter'));
  }
  for (const file of counterFiles) {
    const initial = await readFile(path.join(output, 'stages/00-counter/src/Starter', file));
    const final = await readFile(path.join(work, 'src/Starter', file));
    if (!initial.equals(final)) throw new Error(`Tutorial changed the starter file ${file}`);
  }
  await cp(work, path.join(output, 'source'), { recursive: true });
  await writeFile(path.join(output, 'index.json'), `${JSON.stringify(snapshots, null, 2)}\n`);
  console.log(`Prepared ${patches.length} tutorial stages. Counter source is unchanged.`);
} finally {
  await rm(work, { recursive: true, force: true });
}

async function filesUnder(directory, prefix = '') {
  const files = [];
  for (const entry of await readdir(directory, { withFileTypes: true })) {
    const name = path.join(prefix, entry.name);
    if (entry.isDirectory()) files.push(...await filesUnder(path.join(directory, entry.name), name));
    else files.push(name);
  }
  return files;
}
