from hashlib import sha256
from importlib.machinery import SourceFileLoader
import json
from os import environ
from pathlib import Path
import sys


def require(condition, message):
    if not condition:
        raise ValueError(message)


def read_json(path):
    return json.loads(path.read_bytes())


def verify_and_run():
    tool = Path('.agents/skills/neohaskell-release/scripts/semantic-release').resolve()
    releases = SourceFileLoader('local_semantic_release', str(tool)).load_module()
    import installer_platform

    workspace = Path(environ['RUNNER_TEMP'])
    source = releases.release.Repo(workspace / 'exact-source')
    inputs = workspace / 'inputs'
    artifact = workspace / 'archived'
    evidence = Path(environ['NEO_REHEARSAL_CABAL_EVIDENCE'])
    revision = environ['BASELINE']
    attempt = environ['BASELINE_ATTEMPT']
    target = environ['TARGET']
    plan_input = read_json(inputs / 'plan.json')
    plan = plan_input['plan']
    require(plan_input['revision'] == revision and plan['id'] == attempt, 'Unexpected starter seed identity')
    require(target in releases.release.validate_source_policy(source, plan), 'Archived target does not match the release policy')
    releases.release.verify_generated(source, revision, plan)
    releases.apply_seed(source, plan, revision, inputs)

    report = read_json(artifact / 'platforms' / f'platform-{target}.json')
    binary = artifact / 'native' / f'neo-{target}'
    binary_identity = {'name': binary.name, 'size': binary.stat().st_size, 'sha256': sha256(binary.read_bytes()).hexdigest()}
    require(binary_identity == report['native']['native-neo'], 'Standalone binary did not match the archived platform report')
    for suffix in ('flake.nix', 'flake.lock', 'cabal.project'):
        file_name = f'neo-starter-{suffix}'
        require((inputs / file_name).read_bytes() == (artifact / 'native' / file_name).read_bytes(), f'Mismatched archived seed {suffix}')
    receipt = {'attempt': attempt, 'revision': revision, 'binary_hash': binary_identity['sha256'], 'verified': True}
    require(receipt == read_json(artifact / 'native' / 'consumer.json'), 'Standalone consumer receipt did not match the archived binary')
    print(f'Verified archived {attempt} at {revision}, standalone {binary_identity["sha256"]}, packaged {report["roots"]["neo"]}', flush=True)
    installer_platform.smoke_built_platform(source, plan, revision, target, inputs, artifact / 'platforms')
    installer_platform.run_consumer_contract(source, binary, cabal_evidence=evidence)


def framework_dependencies(plan):
    units = {unit['id']: unit for unit in plan['install-plan']}
    seen = {}
    pending = [unit['id'] for unit in units.values() if unit['pkg-name'] in {'nhcore', 'nhintegrations'} and unit.get('style') == 'global']
    require(pending, 'Expected installed framework units in the Cabal plan')
    while pending:
        name = pending.pop()
        if name in seen:
            continue
        unit = units[name]
        keys = ('id', 'pkg-name', 'pkg-version', 'flags', 'style', 'type', 'component-name', 'depends', 'exe-depends')
        seen[name] = {key: unit.get(key) for key in keys}
        pending.extend(unit.get('depends', []) + unit.get('exe-depends', []))
    return seen


def compare():
    evidence = Path(environ['NEO_REHEARSAL_CABAL_EVIDENCE'])
    results = []
    for stage in ('build', 'test'):
        packaged = evidence / f'package-{stage}'
        standalone = evidence / f'standalone-{stage}'
        plans = [read_json(generation / 'plan.json') for generation in (packaged, standalone)]
        identities = [read_json(generation / 'identity.json') for generation in (packaged, standalone)]
        for generation, plan, identity in zip((packaged, standalone), plans, identities):
            require(identity['plan_sha256'] == sha256((generation / 'plan.json').read_bytes()).hexdigest(), f'{generation} plan digest mismatch')
            local_apps = {unit['pkg-name'] for unit in plan['install-plan'] if unit.get('style') == 'local'}
            require(local_apps == {'neo-consumer-probe'}, f'{generation} generated an unexpected set of local packages: {local_apps}')
        compiler_fields = ('store', 'compiler', 'compiler_info', 'compiler_path', 'global_package_db', 'cabal')
        matches = {field: identities[0][field] == identities[1][field] for field in compiler_fields}
        matches['framework_dependencies'] = framework_dependencies(plans[0]) == framework_dependencies(plans[1])
        matches['framework_registrations'] = identities[0]['registrations'] == identities[1]['registrations']
        results.append({'stage': stage, 'matches': matches, 'framework_units': [sorted(i['registrations']) for i in identities]})
    (evidence / 'comparison.json').write_text(json.dumps(results, indent=2) + '\n')
    print(json.dumps(results, indent=2))
    require(all(all(row['matches'].values()) for row in results), 'Actual Cabal plans or registrations differ between generated projects')


{'run': verify_and_run, 'compare': compare}[sys.argv[1]]()
