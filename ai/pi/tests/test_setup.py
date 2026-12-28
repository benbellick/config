"""Test profile behavior with small examples, independent of the real Pi config."""

from contextlib import redirect_stderr
import importlib.util
import io
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch


SETUP_SCRIPT = Path(__file__).resolve().parents[1] / "setup.py"
spec = importlib.util.spec_from_file_location("pi_setup", SETUP_SCRIPT)
pi_setup = importlib.util.module_from_spec(spec)
spec.loader.exec_module(pi_setup)


class MergeTests(unittest.TestCase):
    def test_objects_merge_recursively(self):
        base = {"editor": {"theme": "light", "fontSize": 12}}
        override = {"editor": {"theme": "dark"}}

        result = pi_setup.merge(base, override)

        self.assertEqual(result, {"editor": {"theme": "dark", "fontSize": 12}})

    def test_arrays_append_profile_entries(self):
        result = pi_setup.merge(["shared"], ["extra"])

        self.assertEqual(result, ["shared", "extra"])

    def test_null_replaces_a_base_value(self):
        result = pi_setup.merge("base-model", None)

        self.assertIsNone(result)


class ProfileTests(unittest.TestCase):
    def setUp(self):
        """Use an empty Git repository; each test supplies its own config files."""
        directory = tempfile.TemporaryDirectory(prefix="pi-profile-")
        self.addCleanup(directory.cleanup)
        self.agent = Path(directory.name)
        self.profile = self.agent / "profiles/lab"
        self.output = self.agent / ".generated/lab"
        subprocess.run(["git", "init", "--quiet", str(self.agent)], check=True)
        self.write(".gitignore", ".generated/\n.setup-profile\n")
        paths = patch.multiple(
            pi_setup,
            AGENT=self.agent,
            PROFILES=self.agent / "profiles",
            PROFILE_FILE=self.agent / ".setup-profile",
        )
        paths.start()
        self.addCleanup(paths.stop)

    def write(self, relative_path, content):
        """Create a fixture file and return its path."""
        path = self.agent / relative_path
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
        return path

    def test_generation_merges_json_at_matching_nested_paths(self):
        self.write("plugin/config.json", '{"enabled": true, "limit": 5}')
        self.write("profiles/lab/plugin/config.json", '{"limit": 10}')

        pi_setup.generate_profile("lab")

        result = json.loads((self.output / "plugin/config.json").read_text())
        self.assertEqual(result, {"enabled": True, "limit": 10})

    def test_generation_includes_profile_only_files(self):
        self.write("profiles/lab/extra.json", '{"enabled": true}')

        pi_setup.generate_profile("lab")

        result = json.loads((self.output / "extra.json").read_text())
        self.assertEqual(result, {"enabled": True})

    def test_profile_text_replaces_base_text(self):
        self.write("instructions.md", "Base instructions")
        self.write("profiles/lab/instructions.md", "Lab instructions")

        pi_setup.generate_profile("lab")

        self.assertEqual((self.output / "instructions.md").read_text(), "Lab instructions")

    def test_inherited_text_links_to_its_source(self):
        source = self.write("instructions.md", "Shared instructions")
        self.profile.mkdir(parents=True)

        pi_setup.generate_profile("lab")

        self.assertEqual((self.output / "instructions.md").resolve(), source)

    def test_editing_generated_json_leaves_base_unchanged(self):
        source = self.write("config.json", '{"theme": "light"}')
        self.profile.mkdir(parents=True)
        pi_setup.generate_profile("lab")

        (self.output / "config.json").write_text('{"theme": "dark"}')

        self.assertEqual(json.loads(source.read_text()), {"theme": "light"})

    def test_generation_does_not_copy_ignored_credentials(self):
        self.write(".gitignore", ".generated/\n.setup-profile\nauth.json\n")
        self.write("auth.json", '{"token": "test-secret"}')
        self.profile.mkdir(parents=True)

        pi_setup.generate_profile("lab")

        self.assertFalse((self.output / "auth.json").exists())

    def test_regeneration_preserves_profile_credentials(self):
        self.profile.mkdir(parents=True)
        pi_setup.generate_profile("lab")
        credentials = self.write(".generated/lab/auth.json", '{"token": "test-secret"}')

        pi_setup.generate_profile("lab")

        self.assertEqual(json.loads(credentials.read_text()), {"token": "test-secret"})

    def test_regeneration_removes_deleted_profile_files(self):
        source = self.write("profiles/lab/extra.json", "{}")
        pi_setup.generate_profile("lab")
        source.unlink()

        pi_setup.generate_profile("lab")

        self.assertFalse((self.output / "extra.json").exists())

    def test_invalid_json_fails_before_creating_output(self):
        self.write("profiles/lab/config.json", "{")

        with self.assertRaisesRegex(ValueError, "Invalid JSON.*config.json"):
            pi_setup.generate_profile("lab")

        self.assertFalse(self.output.exists())

    def test_no_selection_defaults_to_base(self):
        selected = pi_setup.select_profile([])

        self.assertEqual(selected, "none")

    def test_saved_selection_is_reused(self):
        self.profile.mkdir(parents=True)
        self.write(".setup-profile", "lab\n")

        selected = pi_setup.select_profile([])

        self.assertEqual(selected, "lab")

    def test_explicit_none_overrides_saved_profile(self):
        self.profile.mkdir(parents=True)
        self.write(".setup-profile", "lab\n")

        selected = pi_setup.select_profile(["--profile=none"])

        self.assertEqual(selected, "none")

    def test_unknown_profile_is_rejected(self):
        with redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as error:
            pi_setup.select_profile(["--profile=missing"])

        self.assertEqual(error.exception.code, 2)

    def test_deleted_saved_profile_is_rejected(self):
        self.write(".setup-profile", "missing\n")

        with redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as error:
            pi_setup.select_profile([])

        self.assertEqual(error.exception.code, 2)

    def test_cli_generates_and_remembers_selected_profile(self):
        script = self.agent / "setup.py"
        shutil.copyfile(SETUP_SCRIPT, script)
        self.write("profiles/lab/config.json", '{"enabled": true}')

        result = subprocess.run(
            [sys.executable, str(script), "--profile=lab"],
            capture_output=True, text=True, timeout=10,
        )

        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.agent / ".setup-profile").read_text(), "lab\n")
        self.assertEqual(json.loads((self.output / "config.json").read_text()), {"enabled": True})


if __name__ == "__main__":
    unittest.main()
