"""Test base and work setup without touching the live Pi directories."""

import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


REPOSITORY = Path(__file__).resolve().parents[3]
BLACKHOLE_CONFIG = "pi-blackhole/pi-blackhole-config.json"


class SetupTests(unittest.TestCase):
    def setUp(self):
        """Copy source config into a temporary HOME/config checkout."""
        directory = tempfile.TemporaryDirectory(prefix="pi-setup-")
        self.addCleanup(directory.cleanup)
        self.home = Path(directory.name) / "home with spaces"
        self.repository = self.home / "config"
        self.agent = self.repository / "ai/pi"
        self.work = self.agent / ".generated/work"
        self.agent.mkdir(parents=True)
        for name in ("setup.sh", ".zshrc", ".gitignore"):
            shutil.copyfile(REPOSITORY / name, self.repository / name)
        for name in ("setup.py", "settings.json", "mcp.json", "AGENTS.md", "keybindings.json", BLACKHOLE_CONFIG):
            destination = self.agent / name
            destination.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(REPOSITORY / "ai/pi" / name, destination)
        shutil.copytree(REPOSITORY / "ai/pi/profiles", self.agent / "profiles")
        shutil.copytree(REPOSITORY / "ai/shared", self.repository / "ai/shared")
        self.environment = {**os.environ, "HOME": str(self.home), "XDG_CONFIG_HOME": str(self.home / ".config")}
        subprocess.run(["git", "init", "--quiet", str(self.repository)], check=True, env=self.environment)

    def read_config(self, path):
        """Read JSON relative to the base Pi directory."""
        return json.loads((self.agent / path).read_text())

    def write_config(self, path, value):
        """Write a source override or runtime state inside the fixture."""
        destination = self.agent / path
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination.write_text(json.dumps(value))

    def run_setup(self, *arguments, expected_status=0):
        """Run the public shell entry point with an isolated home directory."""
        result = subprocess.run(
            ["bash", str(self.repository / "setup.sh"), *arguments],
            cwd=self.home, env=self.environment, capture_output=True, text=True, timeout=10,
        )
        self.assertEqual(result.returncode, expected_status, result.stdout + result.stderr)
        return result

    def test_base_setup_does_not_generate_or_rewrite_configuration(self):
        originals = {name: (self.agent / name).read_bytes() for name in ("settings.json", "mcp.json", BLACKHOLE_CONFIG)}

        self.run_setup()
        self.run_setup()

        self.assertFalse((self.agent / ".generated").exists())
        self.assertEqual((self.agent / ".setup-profile").read_text(), "none\n")
        for name, content in originals.items():
            self.assertEqual((self.agent / name).read_bytes(), content)

    def test_work_uses_shared_resources_and_keeps_base_files_unchanged(self):
        original_settings = (self.agent / "settings.json").read_bytes()

        self.run_setup("--profile=work")

        settings = self.read_config(".generated/work/settings.json")
        self.assertEqual(settings["extensions"], ["extensions/*.ts"])
        self.assertEqual(settings["prompts"], ["prompts"])
        self.assertEqual(len(settings["skills"]), 14)
        self.assertIn("~/config/ai/shared/skills/substrait", settings["skills"])
        self.assertIn("~/dd/datadog-pi-packages/packages/refresh-models", settings["packages"])
        self.assertEqual(self.read_config(".generated/work/mcp.json"), self.read_config("profiles/work/mcp.json"))
        self.assertEqual(self.read_config(f".generated/work/{BLACKHOLE_CONFIG}"), self.read_config(BLACKHOLE_CONFIG))
        self.assertEqual((self.work / "AGENTS.md").read_bytes(), (self.agent / "AGENTS.md").read_bytes())
        self.assertEqual(self.read_config(".generated/work/keybindings.json"), self.read_config("keybindings.json"))
        self.assertEqual((self.agent / "settings.json").read_bytes(), original_settings)
        self.assertEqual(self.read_config("mcp.json"), {"mcpServers": {}})

    def test_selection_is_remembered_and_reset_keeps_work_state(self):
        self.run_setup("--profile=work")
        self.run_setup()
        self.assertEqual((self.agent / ".setup-profile").read_text(), "work\n")
        self.write_config(".generated/work/auth.json", {"keep": True})

        self.run_setup("--profile=none")
        self.run_setup()

        self.assertEqual((self.agent / ".setup-profile").read_text(), "none\n")
        self.assertEqual(self.read_config(".generated/work/auth.json"), {"keep": True})
        self.assertEqual(self.read_config("mcp.json"), {"mcpServers": {}})

    def test_work_overrides_only_requested_fields(self):
        base = self.read_config("settings.json")
        self.write_config("settings.json", {**base, "enabledModels": ["personal/*"]})
        self.write_config("mcp.json", {"mcpServers": {"shared": {"url": "https://example.com/mcp"}}})
        self.write_config("profiles/work/settings.json", {
            "terminal": {"showImages": False}, "enabledModels": ["work/*"],
        })
        self.write_config("profiles/work/mcp.json", {"mcpServers": {"shared": {"enabled": False}}})
        self.write_config(f"profiles/work/{BLACKHOLE_CONFIG}", {"observerModel": {"id": "work-model"}})

        self.run_setup("--profile=work")

        settings = self.read_config(".generated/work/settings.json")
        self.assertEqual(settings["terminal"], {"hyperlinks": True, "showImages": False})
        self.assertEqual(settings["enabledModels"], ["personal/*", "work/*"])
        self.assertEqual(self.read_config(".generated/work/mcp.json")["mcpServers"]["shared"], {
            "url": "https://example.com/mcp", "enabled": False,
        })
        blackhole = self.read_config(BLACKHOLE_CONFIG)
        blackhole["observerModel"]["id"] = "work-model"
        self.assertEqual(self.read_config(f".generated/work/{BLACKHOLE_CONFIG}"), blackhole)

    def test_new_profile_and_nested_files_need_no_script_changes(self):
        self.write_config("plugins/example/config.json", {"items": [1], "options": {"keep": True, "limit": 5}})
        self.write_config("profiles/lab/plugins/example/config.json", {"items": [2], "options": {"limit": 10}})
        self.write_config("profiles/lab/new-feature.json", {"enabled": True})
        (self.agent / "message.txt").write_text("base message")
        (self.agent / "profiles/lab/message.txt").write_text("lab message")

        self.run_setup("--profile=lab")
        self.run_setup()

        self.assertEqual(self.read_config(".generated/lab/plugins/example/config.json"), {
            "items": [1, 2], "options": {"keep": True, "limit": 10},
        })
        self.assertEqual(self.read_config(".generated/lab/new-feature.json"), {"enabled": True})
        self.assertEqual((self.agent / ".generated/lab/message.txt").read_text(), "lab message")
        self.assertEqual((self.agent / "message.txt").read_text(), "base message")
        self.assertEqual((self.agent / ".setup-profile").read_text(), "lab\n")

    def test_regeneration_preserves_runtime_state_and_refreshes_base_changes(self):
        self.run_setup("--profile=work")
        self.write_config(".generated/work/settings.json", {"defaultModel": "ui-change"})
        state_paths = ("auth.json", ".generated/work/auth.json", ".generated/work/sessions/session.jsonl",
                       ".generated/work/pi-blackhole/pending.json")
        for path in state_paths:
            self.write_config(path, {"keep": True})
        base = self.read_config("settings.json")
        self.write_config("settings.json", {**base, "defaultModel": "updated-base"})

        self.run_setup()

        settings = self.read_config(".generated/work/settings.json")
        self.assertEqual(settings["defaultModel"], "updated-base")
        for path in state_paths:
            self.assertEqual(self.read_config(path), {"keep": True})

    def test_invalid_input_does_not_change_selection_or_generate_files(self):
        self.run_setup("--profile=unknown", expected_status=2)
        self.run_setup()
        (self.agent / "profiles/work/mcp.json").write_text("{")

        result = self.run_setup("--profile=work", expected_status=1)

        self.assertIn("profiles/work/mcp.json", result.stderr)
        self.assertFalse((self.agent / ".generated").exists())
        self.assertEqual((self.agent / ".setup-profile").read_text(), "none\n")

    def test_ignored_state_is_not_inherited_and_source_links_are_safe(self):
        self.write_config("auth.json", {"private": True})
        self.write_config("sessions/existing.json", {"private": True})
        self.write_config("pi-subagents/last-seen-version.json", {"local": True})
        (self.agent / "instructions.md").write_text("shared instructions")
        self.write_config("extra.json", {"base": True})

        self.run_setup("--profile=work")

        self.assertFalse((self.work / "auth.json").exists())
        self.assertFalse((self.work / "sessions").exists())
        self.assertFalse((self.work / "pi-subagents").exists())
        self.assertEqual((self.work / "instructions.md").resolve(), self.agent / "instructions.md")
        self.write_config(".generated/work/extra.json", {"profile": True})
        self.assertEqual(self.read_config("extra.json"), {"base": True})

    def test_removed_profile_files_are_pruned_without_deleting_runtime_state(self):
        self.write_config("profiles/lab/extra.json", {"enabled": True})
        self.run_setup("--profile=lab")
        self.write_config(".generated/lab/auth.json", {"keep": True})
        (self.agent / "profiles/lab/extra.json").unlink()

        self.run_setup()

        self.assertFalse((self.agent / ".generated/lab/extra.json").exists())
        self.assertEqual(self.read_config(".generated/lab/auth.json"), {"keep": True})

    @unittest.skipUnless(shutil.which("zsh"), "Zsh is needed to check .zshrc")
    def test_shell_points_to_base_or_work_after_setup(self):
        (self.agent / "profiles/lab").mkdir()
        for profile in ("none", "work", "lab", "none"):
            with self.subTest(profile=profile):
                self.run_setup(f"--profile={profile}")
                result = subprocess.run(
                    ["zsh", "-f", "-c", 'source "$HOME/config/.zshrc"; print -r -- "$PI_CODING_AGENT_DIR"'],
                    cwd=self.home, env=self.environment, capture_output=True, text=True, timeout=10,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                expected = self.agent if profile == "none" else self.agent / ".generated" / profile
                self.assertEqual(result.stdout.strip(), str(expected))


if __name__ == "__main__":
    unittest.main()
