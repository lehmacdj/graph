#!/usr/bin/env python3
"""Tests of reading_list.py, on made-up files and a made-up repository"""

import pathlib
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest

import reading_list

HERE = pathlib.Path(__file__).resolve().parent


class Reading(unittest.TestCase):
    def read(self, name, text):
        reading_list.errors.clear()
        path = reading_list.ROOT / name
        return reading_list.READERS[path.suffix](path, textwrap.dedent(text))

    def test_haskell(self):
        found = self.read("A.hs", r'''
            spec_store :: Spec
            spec_store = do
              -- it "is a comment"
              describe "a node" do
                it "keeps \"text\" with '\"'" $ f '"' True
                it
                  "goes on \
                  \in the next line" $ x
              it ("opens a " <> kind <> ", again") $ x "no test"
              it (show n) $ x

            test_values :: [TestTree]
            test_values = map testValue values
            ''')
        self.assertEqual([(t.group, t.title, t.line, t.within)
                          for t in found], [
            ("spec_store", "keeps \"text\" with '  '", 6, ("a node",)),
            ("spec_store", "goes on in the next line", 8, ("a node",)),
            ("spec_store", "opens a …, again", 10, ()),
            ("spec_store", "named only while it runs", 11, ()),
            ("test_values", "values", 13, ())])
        self.assertEqual(reading_list.errors, [])

    def test_swift(self):
        found = self.read("A.swift", '''
            // @Test func isAComment() {}
            @Suite struct StoreTests {
                @Test(arguments: [")", "("], [f(1)])
                @MainActor func readsURLsTwice(_ x: String) async {}
                @Test func ends() {}
            }
            ''')
        self.assertEqual([(t.group, t.title, t.line) for t in found], [
            ("StoreTests", "reads URLs twice", 5), ("StoreTests", "ends", 6)])

    def test_what_cannot_be_read_is_an_error(self):
        for name, text in [("A.hs", "\nspec_a, spec_b :: Spec\n"),
                           ("A.swift", "\n@Test(arguments: [1]\n"),
                           ("a.py", "\n    def test_\\\n        a(self):\n"),
                           ("A.lean", "\ntheorem\n  long : True\n")]:
            self.read(name, text)
            self.assertEqual(len(reading_list.errors), 1, name)
            self.assertRegex(reading_list.errors[0], "^%s:2: error: " % name)


class Sentences(unittest.TestCase):
    def test_a_rule_stands_in_its_sentence(self):
        text = "One. If **it** fails, the edit stays ([Edits](a.md#b)). Last."
        told = set()
        self.assertEqual(
            reading_list.sentence("the edit stays", text, told),
            "If it fails, <b>the edit stays</b> (Edits).")
        self.assertEqual(
            reading_list.sentence("If **it** fails", text, told),
            "<b>If it fails</b> …")

    def test_code_stays_whole(self):
        self.assertEqual(
            reading_list.sentence("b` is *", "It sets `a | b` is * twice.",
                                  set()),
            "It sets <b><code>a | b</code> is *</b> twice.")


class List(unittest.TestCase):
    def setUp(self):
        self.root = pathlib.Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.root)
        for name in ("check_rules.py", "reading_list.py"):
            self.write("formalization/" + name, (HERE / name).read_text())
        self.write("docs/storage-sync-next.md",
                   "# Spec\n\n## Chapters\n\n- [B](storage-sync-next/b.md)\n"
                   "- [A](storage-sync-next/a.md)\n")
        for name in "ab":
            self.write("docs/storage-sync-next/%s.md" % name,
                       "# Chapter %s\n\nFirst rule. Second rule.\n" % name)
            self.write("docs/storage-sync-next/%s.toml" % name, """
                [[rule]]
                section = "chapter-%s"
                text = "Second rule."
                gap = "All of it."
                [[rule]]
                section = "chapter-%s"
                text = "First rule."
                ge = "-"
                app = ["T.swift#named"]
                """ % (name, name))
        self.write("T.swift", """
            // It has a comment.
            @Test func named() {}
            @Test func alone() {}
            """)
        self.jj("git", "init")

    def write(self, name, text):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(textwrap.dedent(text))

    def jj(self, *arguments):
        subprocess.run(["jj", *arguments], cwd=self.root, check=True,
                       capture_output=True)

    def make(self):
        self.jj("status")  # so that jj knows the files
        return subprocess.run(
            [sys.executable, "-B", "formalization/reading_list.py", "--write",
             "local/list"],
            cwd=self.root, capture_output=True, text=True)

    def page(self, name):
        return (self.root / "local/list" / name).read_text()

    def test_pages(self):
        self.write("local/list/gone.html", "of a chapter that is gone")
        self.assertEqual(self.make().stderr, "")
        self.assertFalse((self.root / "local/list/gone.html").exists())
        index = self.page("index.html")
        self.assertLess(
            index.index('<a href="b.html">Chapter b</a><td>2<td>1'),
            index.index('<a href="a.html">Chapter a</a><td>2<td>1'))
        self.assertIn(textwrap.dedent("""
            <p><b>First rule.</b></p>
            <ul>
            <li>app: named – It has a comment. <small>T.swift:3</small>
            </ul>
            <p id="no-test-1"><b>Second rule.</b></p>
            <ul>
            <li><b>Nothing checks this.</b>
            <li>Not checked: All of it.
            </ul>
            """), self.page("a.html"))
        unnamed = self.page("tests-that-no-rule-names.html")
        self.assertIn("<li>alone <small>T.swift:4</small>", unnamed)
        self.assertNotIn("<li>named", unnamed)

    def test_a_missing_chapter_is_an_error(self):
        self.write("docs/storage-sync-next/c.md", "# Chapter c\n")
        made = self.make()
        self.assertEqual(made.returncode, 1)
        self.assertEqual(made.stderr, "docs/storage-sync-next.md:3: error: "
                         "the list of chapters lacks c.md\n")
        self.assertFalse((self.root / "local").exists())


if __name__ == "__main__":
    unittest.main()
