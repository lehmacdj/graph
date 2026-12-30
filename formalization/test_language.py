"""The grammar of the command language, and the cases that ge's parser and it
share. cli/src/Models/Command/SyntaxSpec.hs compares ge's parser with them."""
import json
import pathlib
import sys
import unittest

LANGUAGE = pathlib.Path(__file__).resolve().parent / "language"
sys.path.insert(0, str(LANGUAGE))

import peg  # noqa: E402
import tree  # noqa: E402


class Language(unittest.TestCase):
    def test_the_shared_cases_have_the_trees_of_the_grammar(self):
        text = (tree.SHARED / "syntax.json").read_text()
        self.assertEqual(
            text, tree.cases([c["line"] for c in json.loads(text)]),
            "write them with formalization/language/tree.py --write")

    def test_every_rule_occurs_in_a_shared_case(self):
        seen = set()

        def look(node):
            seen.add(node.name)
            for child in node.children:
                look(child)

        grammar = peg.Grammar((LANGUAGE / "syntax.peg").read_text())
        for case in json.loads((tree.SHARED / "syntax.json").read_text()):
            if case["tree"]:
                look(grammar.parse(case["line"], "line"))
        # end is only looked ahead for, which gives no nodes.
        self.assertEqual({"end"}, grammar.rules.keys() - seen)


if __name__ == "__main__":
    unittest.main()
