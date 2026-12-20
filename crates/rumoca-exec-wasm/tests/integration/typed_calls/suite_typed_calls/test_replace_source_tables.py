"""What the fixture staging tool accepts as a structured binder's provenance."""

import unittest

from replace_source_tables import verify_binders


def table(source):
    return {"binders": [{"display_name": "i", "provenance": {"Source": source}}]}


class VerifyBinders(unittest.TestCase):
    def test_a_declaration_id_is_a_canonical_decimal_string(self):
        for source in ["1", "113", str(2**53 + 1), str(2**64 - 1)]:
            self.assertEqual(verify_binders(table(source)), 1, source)

    def test_anything_else_is_refused(self):
        for source in [113, 2**53 + 1, True, None, "", "0", "01", "+1", "-1", " 1", "1\n", "1.0", "x", str(2**64)]:
            with self.assertRaises(ValueError, msg=repr(source)):
                verify_binders(table(source))

    def test_a_generated_binder_names_no_declaration(self):
        self.assertEqual(verify_binders({"binders": [{"display_name": "i", "provenance": "Generated"}]}), 0)


if __name__ == "__main__":
    unittest.main()
