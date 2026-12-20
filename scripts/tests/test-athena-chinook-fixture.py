#!/usr/bin/env python3
"""Offline consistency checks for the static Athena Chinook fixture."""
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / "pro/server/lib/test-harness/src/Harness/Backend/DataConnector/Chinook/Athena.hs"
AGENT_TEST = ROOT / ".buildkite/scripts/data-connectors/test-super-connector-agent-athena-api.sh"


class AthenaChinookFixtureTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.source = FIXTURE.read_text()
        cls.schema = re.search(r"Schema=([^;]+);", cls.source).group(1)

    def test_schema_selection_matches_jdbc_and_agent_fixture(self):
        # The Haskell template contains escaped JSON string delimiters.
        self.assertIn(r'\"schema\": \"' + self.schema + r'\"', self.source)
        agent = AGENT_TEST.read_text()
        self.assertIn("Schema=" + self.schema + ";", agent)
        self.assertIn(f"'[\"AwsDataCatalog\", \"{self.schema}\"]'", agent)

    def test_generated_table_names_use_selected_schema(self):
        self.assertIn(f'"AwsDataCatalog" : "{self.schema}" : fmap Text.toLower table', self.source)

    def test_metadata_tables_relationships_and_permission_filters_use_selected_schema(self):
        references = re.findall(r"\[AwsDataCatalog,\s*([^,\]]+),\s*([^\]]+)\]", self.source)
        self.assertGreater(len(references), 0)
        for schema, table in references:
            with self.subTest(table=table):
                self.assertEqual(self.schema, schema)
        # Logical source naming is independent of the physical database name.
        self.assertIn('backendSourceName = "chinook_athena"', self.source)


if __name__ == "__main__":
    unittest.main()
