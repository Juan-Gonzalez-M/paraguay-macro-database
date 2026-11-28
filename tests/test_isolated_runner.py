"""Focused checks for disposable regression copies and the R entry guard."""
import importlib.util
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

BASE = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('isolated_runner', BASE / 'probar.py')
runner = importlib.util.module_from_spec(spec)
spec.loader.exec_module(runner)

DATA_FILES = ['input/source.csv', 'input_archive/archive_manifest.csv',
              'database/paraguay_macro_pilot.duckdb']


def make_project(root, with_data=True):
    """A minimal repository root in the flat layout: working folders at the top."""
    for name in ['config', 'scripts', 'tests', 'docs', 'outputs']:
        (root / name).mkdir(parents=True)
    if with_data:
        for name in ['input', 'input_archive', 'database']:
            (root / name).mkdir()
        for name in DATA_FILES:
            (root / name).write_bytes(b'original')


class IsolatedRunnerTests(unittest.TestCase):
    def test_fixture_writes_cannot_change_live_inputs(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / 'live'
            make_project(root)
            (root / 'input/alias.csv').symlink_to(root / 'input/source.csv')
            target = runner.prepare(root, Path(tmp) / 'run')
            self.assertFalse((target / 'input/alias.csv').is_symlink())
            (target / 'input/alias.csv').write_bytes(b'changed alias copy')
            self.assertEqual((root / 'input/source.csv').read_bytes(), b'original')
            self.assertTrue((target / '.isolated-test-root').exists())
            for name in DATA_FILES:
                self.assertNotEqual((target / name).stat().st_ino, (root / name).stat().st_ino)
                (target / name).write_bytes(b'modified by test')
                self.assertEqual((root / name).read_bytes(), b'original')

    def test_copy_without_source_data_creates_empty_input_folders(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / 'live'
            make_project(root, with_data=False)
            target = runner.prepare(root, Path(tmp) / 'run')
            for name in ['input', 'input_archive']:
                self.assertTrue((target / name).is_dir(), name)
                self.assertEqual(list((target / name).iterdir()), [], name)
            # The runner adds empty working folders under database/, never a file.
            self.assertEqual([p for p in (target / 'database').rglob('*') if p.is_file()], [])
            self.assertTrue((target / '.isolated-test-root').exists())

    def test_isolated_override_without_marker_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            result = subprocess.run(['Rscript', '--vanilla', str(BASE / 'run_tests.R')],
                                    cwd=tmp, env=dict(os.environ, PARAGUAY_MACRO_TEST_ISOLATED='1'),
                                    capture_output=True, text=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn('Isolated-copy marker is missing', result.stderr)


if __name__ == '__main__':
    unittest.main()
