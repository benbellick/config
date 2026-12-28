"""Link ~/.pi/agent to the base Pi directory or a generated profile."""

import argparse
import json
from pathlib import Path
import shutil
import subprocess
import sys


AGENT = Path(__file__).resolve().parent
PROFILES = AGENT / "profiles"
PROFILE_FILE = AGENT / ".setup-profile"


def read_json(path: Path):
    """Read JSON and include the source path in any parse error."""
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except ValueError as error:
        raise ValueError(f"Invalid JSON in {path}: {error}") from error


def merge(base, overrides):
    """Merge objects recursively, append arrays, and replace other values."""
    if isinstance(base, dict) and isinstance(overrides, dict):
        result = base.copy()
        for key, value in overrides.items():
            result[key] = merge(base.get(key), value)
        return result
    if isinstance(base, list) and isinstance(overrides, list):
        return base + overrides
    return overrides


def source_files(directory: Path) -> set[Path]:
    """List tracked files and non-ignored new files relative to a source directory."""
    result = subprocess.run(
        ["git", "ls-files", "--cached", "--others", "--exclude-standard", "-z", "--", "."],
        cwd=directory, check=True, capture_output=True, text=True,
    )
    return {Path(name) for name in result.stdout.split("\0") if name and (directory / name).is_file()}


def prepare_profile_files(profile: str) -> tuple[set[Path], set[Path], dict[Path, str]]:
    """Return all paths, override paths, and merged JSON text without writing files."""
    overrides = PROFILES / profile
    base_files = {path for path in source_files(AGENT) if path.parts[0] not in ("profiles", ".generated")}
    override_files = source_files(overrides)
    files = base_files | override_files
    json_files = {}
    for path in sorted(files):
        if path.suffix == ".json":
            value = read_json(AGENT / path) if path in base_files else None
            if path in override_files:
                value = merge(value, read_json(overrides / path))
            json_files[path] = json.dumps(value, indent=2, allow_nan=False) + "\n"
    return files, override_files, json_files


def generate_profile(profile: str) -> None:
    """Write prepared files and prune outputs recorded by an earlier generation.

    JSON files are materialized so Pi can write to them without changing the base.
    Other inherited files link to their source; profile replacements are copied.
    """
    files, override_files, json_files = prepare_profile_files(profile)
    overrides = PROFILES / profile
    output = AGENT / ".generated" / profile
    output.mkdir(parents=True, exist_ok=True)
    manifest = output / ".generated-files.json"
    previous_files = read_json(manifest) if manifest.exists() else []
    for name in previous_files:
        if Path(name) not in files:
            (output / name).unlink(missing_ok=True)

    for path in sorted(files):
        destination = output / path
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination.unlink(missing_ok=True)
        if path in json_files:
            destination.write_text(json_files[path], encoding="utf-8")
        elif path in override_files:
            shutil.copyfile(overrides / path, destination)
        else:
            destination.symlink_to(AGENT / path)
    manifest.write_text(json.dumps(sorted(str(path) for path in files), indent=2) + "\n", encoding="utf-8")


def select_profile(arguments=None) -> str:
    """Validate arguments (CLI by default), falling back to the saved profile or base."""
    profiles = []
    if PROFILES.exists():
        profiles = sorted(path.name for path in PROFILES.iterdir()
                          if path.is_dir() and path.name != "none" and not path.name.startswith("."))
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--profile", choices=["none", *profiles])
    profile = parser.parse_args(arguments).profile
    if profile is None:
        profile = PROFILE_FILE.read_text().strip() if PROFILE_FILE.exists() else "none"
    if profile not in ("none", *profiles):
        parser.error(f"Unknown saved profile {profile!r}. Choose a directory in {PROFILES} or use --profile=none.")
    return profile


def main() -> None:
    """Apply and remember the selected profile."""
    profile = select_profile()

    if profile != "none":
        generate_profile(profile)
    directory = AGENT if profile == "none" else AGENT / ".generated" / profile
    link_agent_directory(directory)
    PROFILE_FILE.write_text(f"{profile}\n", encoding="utf-8")
    print(f"Pi directory: {Path.home() / '.pi/agent'} -> {directory}. Restart Pi to use it.")


def link_agent_directory(directory: Path) -> None:
    """Update Pi's standard path while preserving existing non-symlink data."""
    target = Path.home() / ".pi/agent"
    if target.exists() and not target.is_symlink():
        raise FileExistsError(f"{target} already exists. Move it aside to preserve its data, then rerun setup.")
    target.parent.mkdir(parents=True, exist_ok=True)
    if target.is_symlink():
        if target.resolve() == directory.resolve():
            return
        target.unlink()
    target.symlink_to(directory, target_is_directory=True)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, TypeError, subprocess.CalledProcessError) as error:
        print(f"Pi setup failed: {error}", file=sys.stderr)
        sys.exit(1)
