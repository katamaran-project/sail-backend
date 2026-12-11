#!/usr/bin/env python3
"""Tests of source_map_check.py: a correct map has no problems, and each kind of mistake is found.

    python3 -m unittest discover -s tests/coq-tests -p 'test_*.py'

(make test runs them.)
"""

import copy
import json
import tempfile
import unittest
from pathlib import Path

import source_map_check


SAIL = '''default Order dec

register flag : bool

val f : unit -> bool
function f() = flag
'''

ROCQ = '''Inductive Reg : Ty -> Set :=
  | flag : Reg (ty.bool).

Definition fun_f : Stm [] (ty.bool) :=
  stm_seq (stm_read_register flag)
          (stm_read_register flag).
'''

def at(line, column):
    return {'line': line, 'column': column}


# Correct: every position is checked against the two texts above
MAP = {
    'version': 1,
    'generator': {'sail': '0.20.3'},
    'root': None,   # the sandbox
    'library_directories': [],
    'sources': [{'path': 'model.sail'}],
    'outputs': ['machine.v'],
    'definitions': [
        {'name': 'flag', 'kind': 'register',
         'sail': [{'source': 0, 'start': at(3, 0), 'end': at(3, 20), 'kind': 'register'}]},
        {'name': 'f', 'kind': 'function',
         'sail': [{'source': 0, 'start': at(5, 0), 'end': at(5, 20), 'kind': 'val'},
                  {'source': 0, 'start': at(6, 0), 'end': at(6, 19), 'kind': 'function'}]},
    ],
    'spans': [
        {'output': 0, 'start': at(2, 2), 'end': at(2, 24), 'role': 'register', 'definition': 0},
        {'output': 0, 'start': at(4, 0), 'end': at(6, 35), 'role': 'body', 'definition': 1},
        {'output': 0, 'start': at(5, 2), 'end': at(6, 34), 'role': 'statement', 'definition': 1,
         'sail': {'source': 0, 'start': at(6, 15), 'end': at(6, 19)}},
        {'output': 0, 'start': at(5, 29), 'end': at(5, 33), 'role': 'reference', 'definition': 0},
        {'output': 0, 'start': at(6, 29), 'end': at(6, 33), 'role': 'reference', 'definition': 0},
    ],
    'untranslated': [],
    'ignored': [],
}


class SourceMapCheckTests(unittest.TestCase):

    def check(self, source_map):
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            (directory / 'model.sail').write_text(SAIL)
            (directory / 'machine.v').write_text(ROCQ)
            source_map = copy.deepcopy(source_map)
            source_map['root'] = str(directory)
            (directory / source_map_check.MAP_NAME).write_text(json.dumps(source_map))
            return source_map_check.check(directory)

    def assert_problem(self, source_map, fragment):
        problems = self.check(source_map)
        self.assertTrue(any(fragment in problem for problem in problems),
                        f'expected a problem with {fragment!r}, got {problems}')

    def changed(self, change):
        source_map = copy.deepcopy(MAP)
        change(source_map)
        return source_map

    def test_correct_map(self):
        self.assertEqual([], self.check(MAP))

    def test_no_map(self):
        with tempfile.TemporaryDirectory() as directory:
            self.assertEqual([], source_map_check.check(directory))

    def test_span_one_line_off(self):
        def change(source_map):
            source_map['spans'][1]['start'] = at(3, 0)
        self.assert_problem(self.changed(change), 'not a Definition fun_')

    def test_span_outside_output(self):
        def change(source_map):
            source_map['spans'][0]['end'] = at(2, 80)
        self.assert_problem(self.changed(change), 'outside its output')

    def test_missing_body_span(self):
        def change(source_map):
            del source_map['spans'][1:]
        self.assert_problem(self.changed(change), 'no body span')

    def test_missing_register_span(self):
        def change(source_map):
            del source_map['spans'][0]
            for span in source_map['spans']:
                span['definition'] = 1
        self.assert_problem(self.changed(change), 'no register span')

    def test_statement_outside_body(self):
        def change(source_map):
            source_map['spans'][2]['start'] = at(1, 0)
        self.assert_problem(self.changed(change), 'not inside a body of its definition')

    def test_statement_of_another_definition(self):
        def change(source_map):
            source_map['spans'][2]['definition'] = 0
        self.assert_problem(self.changed(change), 'not inside a body of its definition')

    def test_missing_register_reference(self):
        def change(source_map):
            del source_map['spans'][4]
        self.assert_problem(self.changed(change), 'no reference span for the register')

    def test_reference_not_a_name(self):
        def change(source_map):
            source_map['spans'][3]['start'] = at(5, 28)
        self.assert_problem(self.changed(change), 'not a name')

    def test_reference_to_another_kind(self):
        def change(source_map):
            source_map['definitions'][0]['kind'] = 'value'
        self.assert_problem(self.changed(change), 'refers to a value')

    def test_sail_range_of_another_kind(self):
        def change(source_map):
            source_map['definitions'][1]['sail'][1]['start'] = at(5, 0)
        self.assert_problem(self.changed(change), 'does not start with function')

    def test_sail_range_without_the_name(self):
        def change(source_map):
            source_map['definitions'][0]['name'] = 'other'
        self.assert_problem(self.changed(change), 'does not contain its name')

    def test_sail_range_outside_file(self):
        def change(source_map):
            source_map['spans'][2]['sail']['end'] = at(60, 0)
        self.assert_problem(self.changed(change), 'outside model.sail')

    def test_missing_source(self):
        def change(source_map):
            source_map['sources'][0]['path'] = 'missing.sail'
        self.assert_problem(self.changed(change), 'no such file')


if __name__ == '__main__':
    unittest.main()
