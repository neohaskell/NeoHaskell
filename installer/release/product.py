"""Installer product versions and native asset names."""
import hashlib
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
CONFIG = json.loads(Path(__file__).with_name("config.json").read_bytes())
TARGET_POLICY = "native-v2"
TARGETS = ("aarch64-apple-darwin", "x86_64-unknown-linux-gnu")
IMPACTS = {"none": 0, "compatible": 1, "breaking": 2}


def targets_for(plan):
    if plan.get("target_policy") != TARGET_POLICY:
        raise ValueError("Unsupported native target policy")
    return TARGETS


def digest(value):
    return hashlib.sha256(
        value.encode() if isinstance(value, str) else value
    ).hexdigest()


def version(value):
    if not re.fullmatch(r"0\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)", value):
        raise ValueError(f"Expected a stable pre-1.0 version, got {value!r}")
    return tuple(map(int, value.split(".")))


def bump(previous, impact):
    _, major, patch = version(previous)
    if impact not in IMPACTS:
        raise ValueError("Unknown release impact")
    if impact == "none":
        return previous
    return f"0.{major + 1}.0" if impact == "breaking" else f"0.{major}.{patch + 1}"


def group_config(group):
    if group not in CONFIG["groups"]:
        raise ValueError(f"Unsupported release group: {group}")
    return CONFIG["groups"][group]


def change_version(text, path, package, target):
    if path.endswith("neo.json"):
        data = json.loads(text)
        if data.get("name") != package or not isinstance(data.get("version"), str):
            raise ValueError(f"{path}: cannot uniquely update {package}")
        data["version"] = target
        return json.dumps(data, indent=2, ensure_ascii=False) + "\n"
    if path.endswith(".cabal"):
        result, count = re.subn(
            r"(?mi)^(version:\s*)[^\n]+", lambda m: m[1] + target, text, count=1
        )
    elif path.endswith("Cargo.toml"):
        match = re.search(r"(?ms)^\[package\]\n.*?(?=^\[|\Z)", text)
        if not match:
            raise ValueError(f"{path}: missing package")
        block, count = re.subn(
            r'(?m)^version = "[^"]+"', f'version = "{target}"', match[0], count=1
        )
        result = text[: match.start()] + block + text[match.end() :]
    else:
        pattern = (
            r'(?ms)^\[\[package\]\]\nname = "'
            + re.escape(package)
            + r'"\nversion = "[^"]+"'
        )
        result, count = re.subn(
            pattern,
            '[[package]]\nname = "' + package + '"\nversion = "' + target + '"',
            text,
        )
    if count != 1:
        raise ValueError(f"{path}: cannot uniquely update {package}")
    return result
