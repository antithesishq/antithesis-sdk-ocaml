import os
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from release import CHANGELOG, check, git, prepare


class ReleaseTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.addCleanup(os.chdir, Path.cwd())
        os.chdir(tmp.name)
        self.out = Path(tmp.name) / "runner"
        self.out.mkdir()
        env = patch.dict(os.environ, GITHUB_OUTPUT=str(self.out / "outputs"))
        env.start()
        self.addCleanup(env.stop)
        git("init", "-q")
        git("config", "user.email", "test@example.org")
        git("config", "user.name", "Tester")
        CHANGELOG.write_text("# Changelog\n\n## 1.2.3 - 2026-01-01\n\nOlder entry.\n")
        self.note("previous", "patch", "Earlier PR.")
        self.commit()
        self.base = git("rev-parse", "HEAD")

    def note(self, name, kind, body):
        Path("RELEASE").mkdir(exist_ok=True)
        Path(f"RELEASE/{name}.md").write_text(f"RELEASE_TYPE: {kind}\n\n{body}\n")

    def commit(self):
        git("add", "-A")
        git("commit", "-qm", "Change")

    def test_skip_waives_only_this_pr(self):
        Path("dune-project").touch()
        self.commit()
        with self.assertRaisesRegex(ValueError, "skip release"):
            check(self.base, False)
        check(self.base, True)
        self.note("new", "minor", "New feature.")
        self.commit()
        check(self.base, False)
        with self.assertRaisesRegex(ValueError, "label"):
            check(self.base, True)

    def test_invalid_notes(self):
        for kind, body in [("other", "Example"), ("patch", " ")]:
            self.note("invalid", kind, body)
            self.commit()
            with self.assertRaisesRegex(ValueError, "RELEASE_TYPE"):
                check(self.base, False)

    def test_patch(self):
        prepare("", self.out)
        self.assertEqual(git("tag"), "v1.2.4")

    def test_major_overrides_minor_and_patch(self):
        self.note("feature", "minor", "New feature.")
        self.note("breaking", "major", "Breaking change.")
        self.commit()
        prepare("", self.out)
        self.assertEqual(git("tag"), "v2.0.0")

    def test_prepare_and_retry(self):
        self.note("another", "minor", "New feature.")
        self.commit()
        prepare("", self.out)
        head = git("rev-parse", "HEAD")
        self.assertEqual(git("rev-parse", "v1.3.0"), head)
        self.assertFalse(git("ls-tree", "HEAD", "RELEASE"))
        changelog = git("show", "HEAD:CHANGELOG.md")
        self.assertTrue(changelog.startswith("# Changelog\n\n## 1.3.0 - "))
        self.assertIn("New feature.\n\nEarlier PR.\n\n## 1.2.3", changelog)
        prepare("", self.out)
        prepare("v1.3.0", self.out)
        self.assertEqual(git("rev-parse", "HEAD"), head)
        self.assertEqual((self.out / "notes.md").read_text(), "New feature.\n\nEarlier PR.\n")
