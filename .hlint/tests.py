import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
GATE = Path("infra/cicd/lint-dialect.sh")
INPUTS = [
    GATE,
    Path(".hlint.yaml"),
    Path(".hlint/cabal_extensions.py"),
    Path(".hlint/source_rules.py"),
    Path("core/nhcore.cabal"),
    Path("packages/nh-foundations/nh-foundations.cabal"),
    Path("packages/nh-launcher/nh-launcher.cabal"),
    Path("integrations/nhintegrations.cabal"),
    Path("testbed/nhtestbed.cabal"),
    Path("neoctl/neoctl.cabal"),
    Path("neo/assets/templates/project.cabal.j2"),
]
SUPPRESSED = '{-# ANN module ("HLint: ignore" :: String) #-}\n'
BOOLEAN_CASE = "choose flag yes no = case flag of\n  True -> yes\n  False -> no\n"
TEXT_IMPORTS = "import LinkedList (LinkedList)\nimport Char (Char)\n"
DEFER = "data Deferred value = Deferred (() -> value)\ndefer ~value = Deferred (\\_ -> value)\n"
LAZY_PATTERN = "Redundant irrefutable pattern"


class DialectContract(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        repository = tempfile.TemporaryDirectory()
        cls.addClassCleanup(repository.cleanup)
        cls.root = Path(repository.name)
        for path in INPUTS:
            target = cls.root / path
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(ROOT / path, target)
        subprocess.run(["git", "init", "-q"], cwd=cls.root, check=True)

    def check(self, body, rule=None, *, module="Example", file="core/core/Example.hs", prefix="", status=None):
        fixture = self.root / file
        fixture.parent.mkdir(parents=True, exist_ok=True)
        fixture.write_text(f"{prefix}module {module} where\n{body}", encoding="utf-8")
        try:
            result = subprocess.run(
                ["sh", GATE], cwd=self.root, text=True, capture_output=True,
            )
        finally:
            fixture.unlink()
        output = result.stdout + result.stderr
        expected = int(rule is not None) if status is None else status
        self.assertEqual(result.returncode, expected, output)
        if rule is not None:
            self.assertIn(rule, output)

    def test_boolean_cases_require_known_constructor_imports(self):
        aliased_case = BOOLEAN_CASE.replace("True", "B.True").replace("False", "B.False")
        for body in [
            "import Basics\n" + BOOLEAN_CASE + SUPPRESSED,
            "import Core qualified as B\n" + aliased_case,
        ]:
            self.check(body, "NeoHaskell: use if for Bool")
        for body in [
            "import Other qualified as B\n" + aliased_case,
            "import Basics hiding (Bool(..))\ndata Flag = True | False\n" + BOOLEAN_CASE,
            "import Basics\n" + BOOLEAN_CASE.replace("False", "_"),
        ]:
            self.check(body)

    def test_direct_text_parameters_include_callback_inputs(self):
        for signature in [
            "consume :: LinkedList Char -> Int",
            "consume :: (LinkedList Char -> Text) -> Int",
            "(<+>) :: LinkedList (Char) -> Int",
        ]:
            self.check(TEXT_IMPORTS + signature + "\n" + SUPPRESSED, "NeoHaskell: use Text parameters")
        for signature in [
            "produce :: Text -> LinkedList Char",
            "consume :: (Text -> LinkedList Char) -> Int",
            "consume :: Maybe (LinkedList Char) -> Int",
        ]:
            self.check(TEXT_IMPORTS + signature + "\n")
        self.check("import Other qualified as O\nconsume :: O.LinkedList O.Char -> Int\n")

    def test_text_conversion_allowance_requires_the_owning_file(self):
        body = TEXT_IMPORTS + "fromLinkedList :: LinkedList Char -> Text\n"
        self.check(body, module="Text", file="packages/nh-foundations/src/Text.hs")
        self.check(body, "NeoHaskell: use Text parameters", module="Text")

    def test_fmt_conversion_requires_the_core_quasiquote(self):
        body = "import Text qualified\nrender = Text.fromLinkedList [fmt|sample|]\n"
        self.check("import Basics (fmt)\n" + body + SUPPRESSED, "NeoHaskell: fmt already produces Text")
        self.check("import Other (fmt)\n" + body)

    def test_import_ownership_remains_mandatory(self):
        body = "import Control.Exception qualified as Raw\nprotect action = Raw.mask_ action\n"
        self.check(body + SUPPRESSED, "Avoid restricted module")
        self.check(body, module="Task")

    def test_lambda_case_is_rejected_even_when_the_edition_enables_it(self):
        cabal = self.root / "core/nhcore.cabal"
        original = cabal.read_text(encoding="utf-8")
        self.addCleanup(cabal.write_text, original, encoding="utf-8")
        cabal.write_text(original.replace("GHC2021", "GHC2024"), encoding="utf-8")
        for expression in [
            r"\case { Just value -> value; Nothing -> 0 }",
            r"\cases { Just value _ -> value; Nothing fallback -> fallback }",
            "\\ {- explain -}\n  case { Just value -> value; Nothing -> 0 }",
        ]:
            with self.subTest(expression=expression):
                self.check("choose = " + expression + "\n" + SUPPRESSED, "NeoHaskell: name lambda arguments")
        self.check("choose = \\input -> case input of { Just n -> n; Nothing -> 0 }\n")

    def test_lambda_case_enablement_cannot_be_waived(self):
        for prefix in ["{-# LANGUAGE LambdaCase #-}\n", "{-# LANGUAGE Strict,\n  LambdaCase #-}\n"]:
            with self.subTest(prefix=prefix):
                self.check("value = 1\n" + SUPPRESSED, "NeoHaskell: remove LambdaCase", prefix=prefix)
        self.check("value = 1\n", "Source OPTIONS_GHC language flags",
                   prefix="{-# OPTIONS_GHC -XLambdaCase #-}\n", status=2)

    def test_lambda_case_ignores_literals_comments_and_longer_identifiers(self):
        self.check(r"""-- \case
{- nested {- \cases -} and {-# LANGUAGE LambdaCase #-} -}
text = "\\case and \\cases"
quote = [fmt|\case|]
choose = \caseName -> caseName + 1
select = \cases' -> cases' + 1
""")

    def test_strict_pragmas_follow_source_order_and_ignore_comments(self):
        self.check(DEFER, prefix="{-# LANGUAGE NoStrict, Strict #-}\n")
        self.check(DEFER, LAZY_PATTERN, prefix="{-# LANGUAGE Strict, NoStrict #-}\n")
        self.check(DEFER, LAZY_PATTERN, prefix="{-# LANGUAGE NoStrict #-}\n-- example: {-# LANGUAGE Strict #-}\n")
        self.check(DEFER, LAZY_PATTERN, prefix="{- example: {-# LANGUAGE Strict #-} -}\n{-# LANGUAGE NoStrict #-}\n")

    def test_normalization_preserves_original_filename_and_line(self):
        self.check(
            "first values = values !! 0\n", "core/core/Example.hs:5:16: Use head",
            prefix="{-# LANGUAGE\n  Strict, QuasiQuotes\n #-}\n",
        )

    def test_source_language_setup_errors_cannot_be_suppressed(self):
        for prefix, message in [
            ("{-# OPTIONS_GHC -XNoStrict #-}\n", "Source OPTIONS_GHC language flags"),
            ('{-# LINE 20 "generated.hs" #-}\n', "Source LINE pragmas"),
        ]:
            self.check(SUPPRESSED + "value = 1\n", message, prefix=prefix, status=2)
        self.check("value = (\n", "Parse error", status=2)

    def test_profiles_follow_maintained_cabal_and_starter_sources(self):
        self.check(DEFER)
        self.check(DEFER, file="packages/nh-launcher/src/Example.hs")
        self.check(DEFER, file="neo/starter/src/Example.hs")
        self.check(DEFER, file="website/public/examples/Example.hs")

        cabal = self.root / "packages/nh-launcher/nh-launcher.cabal"
        original = cabal.read_text(encoding="utf-8")
        self.addCleanup(cabal.write_text, original, encoding="utf-8")
        lazy = original.replace("    Strict\n", "    NoStrict\n")
        cabal.write_text(lazy, encoding="utf-8")
        self.check(DEFER, LAZY_PATTERN, file="packages/nh-launcher/src/Example.hs")

        relocated = lazy.replace("hs-source-dirs: src", "hs-source-dirs: src_next")
        cabal.write_text(relocated, encoding="utf-8")
        self.check(DEFER, LAZY_PATTERN, file="packages/nh-launcher/src_next/Example.hs")

    def test_cabal_common_stanzas_and_compiler_flag_precedence(self):
        cabal = self.root / "core/nhcore.cabal"
        self.addCleanup(cabal.write_text, cabal.read_text(encoding="utf-8"), encoding="utf-8")
        cabal.write_text(
            "common base\n  default-extensions: Strict\n"
            "common inherited\n  import: base\n"
            "library\n  import: inherited\n  hs-source-dirs: strict\n"
            "test-suite lazy\n  import: inherited\n  hs-source-dirs: lazy\n"
            "  default-extensions: Strict\n  ghc-options: -XNoStrict\n",
            encoding="utf-8",
        )
        self.check(DEFER, file="core/strict/Example.hs")
        self.check(DEFER, LAZY_PATTERN, file="core/lazy/Example.hs")

    def test_unsupported_cabal_profiles_fail_with_a_diagnostic(self):
        cabal = self.root / "core/nhcore.cabal"
        self.addCleanup(cabal.write_text, cabal.read_text(encoding="utf-8"), encoding="utf-8")
        for text, message in [
            ("common cycle\n  import: cycle\nlibrary\n  import: cycle\n", "Invalid common stanza"),
            ("library\n  hs-source-dirs: elsewhere\n", "No Cabal component"),
            (
                "library\n  hs-source-dirs: core\ntest-suite other\n  hs-source-dirs: core\n"
                "  default-extensions: Strict\n",
                "Conflicting component",
            ),
            ("library\n  if flag(strict)\n    default-extensions: Strict\n", "Conditional Cabal"),
        ]:
            cabal.write_text(text, encoding="utf-8")
            self.check("value = 1\n", message, status=2)


if __name__ == "__main__":
    unittest.main()
