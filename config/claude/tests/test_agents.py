"""Keep the two implementer agents in step.

implementer-deep.md is "the same contract as implementer": an agent file cannot
include another, so the shared paragraphs are copied. This fails when a shared
paragraph changes in one file only.
"""
import os
import unittest

AGENTS = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "agents")
# the paragraphs each agent has for itself, by their opening words
OWN = {
    "implementer.md": ["Do not consult the advisor for design"],
    "implementer-deep.md": ["Before you commit to any choice the spec leaves open", "Bolt-on is the one exception"],
}


def body(name):
    with open(os.path.join(AGENTS, name)) as f:
        text = f.read().split("---\n", 2)[2]
    return [p.strip() for p in text.split("\n\n") if p.strip()]


def shared(name):
    return [p for p in body(name) if not p.startswith(tuple(OWN[name]))]


class ImplementerAgents(unittest.TestCase):
    def test_each_own_paragraph_is_there(self):
        for name, openings in OWN.items():
            for opening in openings:
                with self.subTest(agent=name, paragraph=opening):
                    self.assertEqual(sum(p.startswith(opening) for p in body(name)), 1)

    def test_the_shared_paragraphs_match(self):
        self.maxDiff = None
        self.assertEqual(shared("implementer.md"), shared("implementer-deep.md"))

    def test_the_deep_agent_never_sends_work_to_the_advisor(self):
        # it runs on fable (MODEL_ROUTING.md, Advisor): the one advisor sentence is the ban
        mentions = [s for p in body("implementer-deep.md") for s in p.split(". ") if "advisor" in s.lower()]
        self.assertEqual(len(mentions), 1, mentions)
        self.assertTrue(mentions[0].startswith("Do not call the advisor"), mentions[0])


if __name__ == "__main__":
    unittest.main()
