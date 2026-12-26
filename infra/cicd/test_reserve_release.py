import os
import subprocess
import tempfile
import unittest

from reserve_release import command, disposition


class SelectionTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.addCleanup(os.chdir, os.getcwd())
        os.chdir(work.name)
        command("git", "init", "-q")
        command("git", "config", "user.email", "fixture@example.invalid")
        command("git", "config", "user.name", "Fixture")
        self.a, self.b = [self.commit(label) for label in ("A", "B")]
        self.draft = dict(tag_name="neo-v1.2.3", draft=True, prerelease=False,
                          target_commitish=self.a, name="neo-v1.2.3 (run 12)")

    def commit(self, label):
        command("git", "-c", "commit.gpgSign=false", "commit", "-q", "--allow-empty", "-m", label)
        return command("git", "rev-parse", "HEAD")

    def test_select_delayed_a_once_and_resume_only_its_original_run(self):
        self.assertIsNone(disposition([], "neo-v1.2.3", self.a, self.draft["name"]))
        self.assertIsNone(disposition([self.draft], "neo-v1.2.3", self.a, self.draft["name"]))
        self.assertIn("Duplicate", disposition([self.draft], "neo-v1.2.3", self.a, "other"))
        with self.assertRaisesRegex(ValueError, "Finish"):
            disposition([self.draft], "neo-v1.2.3", self.b, "next")

    def test_late_a_cannot_replace_b_even_when_version_would_be_higher(self):
        newer = dict(self.draft, target_commitish=self.b)
        self.assertIn("Superseded", disposition([newer], "neo-v2.0.0", self.a, "late"))
        command("git", "tag", "neo-v1.2.3", self.b)
        published = dict(newer, draft=False)
        self.assertIn("covered", disposition([published], "neo-v1.2.3", self.a, "late"))
        with self.assertRaises(subprocess.CalledProcessError):
            disposition([published], "neo-v2.0.0", self.a, "late")


if __name__ == "__main__":
    unittest.main()
