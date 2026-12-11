#!/usr/bin/env python3
"""Check a source map against the files it names.

The plugin writes a source map with `(source-map FILE)`: a JSON file that links the
generated Rocq to the Sail code (see microsail/SourceMap/Writer.ml for the format).
This checker needs no expectations written by hand: it reads the text at every
position of the map, in the generated files and in the Sail files, and checks
that it is what the map says it is.

- Every span lies in its output, and every Sail range in its Sail file.
- A body span is a `Definition fun_...`, a register span a constructor line
  `| r : Reg ...`, a value span a `Definition`.
- A statement span lies inside a body span of the definition it points at.
- A reference span is a single name, and points at a function, a register or a type.
- The Sail text of each range of a definition starts with the keyword of the
  range's kind (`function`, `register`, ...) and contains the definition's name.
- Every `Definition fun_...` and every register constructor in the outputs has a span,
  and so has, in a body, the register of every `stm_read_register` and `stm_write_register`,
  and the type of every `ty.enum`, `ty.union` and `ty.record`.

The e2e runner (run-tests.py) runs it on every test; on its own:

    ./source_map_check.py SANDBOX [SANDBOX ...]

where SANDBOX is the directory in which Sail ran, holding source-map.json.
"""

import json
import re
import sys
from pathlib import Path


MAP_NAME = 'source-map.json'


# The keywords that start the Sail text of a definition of each kind. A function that
# Sail generates from a mapping (foo_forwards) has the mapping's range, and a scattered function
# that of its `scattered function` declaration; the val that Sail adds for a function without one
# has the function's, and the val of an `instantiation` that of the instantiation.
KEYWORDS = {
    'function':  ('function', 'mapping', 'scattered'),
    'val':       ('val', 'function', 'mapping', 'instantiation'),
    'scattered': ('scattered',),
    'register': ('register',),
    'value':    ('let',),
    'type':     ('type', 'enum', 'struct', 'union', 'bitfield', 'newtype', 'scattered'),
    'mapping':  ('mapping',),
    'overload': ('overload',),
    'default':  ('default',),
    'pragma':   ('$',),
}

# The functions that Sail generates from a mapping foo are named foo plus one of these
MAPPING_SUFFIXES = ('_forwards_matches', '_backwards_matches', '_forwards', '_backwards')

REGISTER_CONSTRUCTOR = re.compile(rb'^\s*\| \S+\s+: Reg ')
FUNCTION_BODY = re.compile(rb'^\s*Definition fun_')

# A reference is a Rocq name (ty.word for a type abbreviation); it points at a definition of one of these kinds
NAME = re.compile(rb"^[A-Za-z_][A-Za-z0-9_'.]*$")
REFERENCED_KINDS = ('function', 'val', 'register', 'type')

# The names in a body that have a reference span: the register of a register access, and the
# type of ty.enum, ty.union and ty.record (of a family too, as in ty.union (Uu 8))
REFERENCING = (
    ('register', re.compile(rb'\bstm_(?:read|write)_register\s+([A-Za-z_][A-Za-z0-9_\']*)')),
    ('type', re.compile(rb'\bty\.(?:enum|union|record)\s+\(?([A-Za-z_][A-Za-z0-9_\']*)')),
)


def position(position):
    """A position {"line": ..., "column": ...} as a pair, which compares in text order."""
    return (position['line'], position['column'])


def text_at(lines, start, end):
    """The text between two positions {"line": ..., "column": ...} (lines from 1, columns in bytes, end exclusive), or None if outside."""
    (start_line, start_column), (end_line, end_column) = position(start), position(end)
    if not (1 <= start_line <= end_line <= len(lines)):
        return None
    if start_column > len(lines[start_line - 1]) or end_column > len(lines[end_line - 1]):
        return None
    if start_line == end_line:
        if start_column > end_column:
            return None
        return lines[start_line - 1][start_column:end_column]
    return b'\n'.join([lines[start_line - 1][start_column:]]
                      + lines[start_line:end_line - 1]
                      + [lines[end_line - 1][:end_column]])


def read_lines(path):
    return path.read_bytes().split(b'\n')


def names_of(definition):
    """The names that may appear in a definition's Sail text: its own, and for a function made from a mapping, the mapping's."""
    names = []
    for name in definition.get('name', '').split(', '):
        if not name:
            continue
        names.append(name)
        for suffix in MAPPING_SUFFIXES:
            if name.endswith(suffix):
                names.append(name[:-len(suffix)])
                break
    return names


def source_file(source_map, source):
    """The file of a source: below root, or <file> in one of the library directories."""
    path = source['path']
    if source.get('library'):
        for directory in source_map['library_directories']:
            candidate = Path(directory) / path[1:-1]
            if candidate.is_file():
                return candidate
        return None
    return Path(source_map['root']) / path


def check(directory):
    """The problems of the source map in directory, as messages; empty if there are none or there is no map."""
    # a map that is not valid JSON, lacks a field or has an index out of range is one problem, not an exception
    try:
        return check_map(directory)
    except (ValueError, KeyError, IndexError, TypeError) as error:
        return [f'malformed {MAP_NAME}: {error!r}']


def check_map(directory):
    directory = Path(directory)
    map_path = directory / MAP_NAME
    if not map_path.exists():
        return []
    source_map = json.loads(map_path.read_text())
    problems = []

    if source_map.get('version') != 1:
        return [f'unknown version {source_map.get("version")}']

    sources = []
    for source in source_map['sources']:
        path = source_file(source_map, source)
        if path is None or not path.is_file():
            problems.append(f'source {source["path"]}: no such file')
            sources.append(None)
        else:
            sources.append(read_lines(path))

    outputs = []
    for output in source_map['outputs']:
        path = directory / output
        if not path.is_file():
            problems.append(f'output {output}: no such file')
            outputs.append(None)
        else:
            outputs.append(read_lines(path))

    def sail_text(where, sail_range):
        lines = sources[sail_range['source']]
        if lines is None:
            return None
        text = text_at(lines, sail_range['start'], sail_range['end'])
        if text is None:
            problems.append(f'{where}: Sail range {position(sail_range["start"])}-{position(sail_range["end"])} outside '
                            f'{source_map["sources"][sail_range["source"]]["path"]}')
        return text

    definitions = source_map['definitions']
    for definition in definitions:
        where = f'definition {definition.get("name", "(no name)")} ({definition["kind"]})'
        for sail_range in definition['sail']:
            text = sail_text(where, sail_range)
            if text is None or sail_range.get('generated'):
                continue
            text = text.decode(errors='replace').lstrip()
            keywords = KEYWORDS.get(sail_range.get('kind', definition['kind']))
            if keywords is not None and not text.startswith(keywords):
                problems.append(f'{where}: its Sail text does not start with {" or ".join(keywords)}: {text[:60]!r}')
            names = names_of(definition)
            if names and not any(name in text for name in names):
                problems.append(f'{where}: its Sail text does not contain its name: {text[:60]!r}')

    bodies = {}   # output -> body spans
    for span in source_map['spans']:
        lines = outputs[span['output']]
        if lines is None:
            continue
        where = f'{source_map["outputs"][span["output"]]}:{span["start"]["line"]} {span["role"]} span'
        text = text_at(lines, span['start'], span['end'])
        if text is None or not text.strip():
            problems.append(f'{where}: outside its output, or empty')
            continue
        role = span['role']
        if role == 'body':
            bodies.setdefault(span['output'], []).append(span)
            if not text.startswith(b'Definition fun_'):
                problems.append(f'{where}: not a Definition fun_...: {text[:60]!r}')
        elif role == 'register':
            if not REGISTER_CONSTRUCTOR.match(text):
                problems.append(f'{where}: not a register constructor: {text[:60]!r}')
        elif role == 'value':
            if not text.startswith(b'Definition '):
                problems.append(f'{where}: not a Definition: {text[:60]!r}')
        elif role == 'statement':
            if 'definition' not in span:
                problems.append(f'{where}: no definition')
            elif not any(body['definition'] == span['definition']
                         and position(body['start']) <= position(span['start'])
                         and position(span['end']) <= position(body['end'])
                         for body in bodies.get(span['output'], [])):
                problems.append(f'{where}: not inside a body of its definition')
            sail_text(where, span['sail'])
        elif role == 'reference':
            if not NAME.match(text):
                problems.append(f'{where}: not a name: {text[:60]!r}')
            if 'definition' not in span:
                problems.append(f'{where}: no definition')
            elif 0 <= span['definition'] < len(definitions) and definitions[span['definition']]['kind'] not in REFERENCED_KINDS:
                problems.append(f'{where}: refers to a {definitions[span["definition"]]["kind"]}')
        if 'definition' in span and not 0 <= span['definition'] < len(definitions):
            problems.append(f'{where}: no definition {span["definition"]}')

    # every body and register in the outputs has a span
    for index, lines in enumerate(outputs):
        if lines is None:
            continue
        starts = {(span['start']['line'], span['role']) for span in source_map['spans'] if span['output'] == index}
        for number, line in enumerate(lines, start=1):
            for pattern, role in ((FUNCTION_BODY, 'body'), (REGISTER_CONSTRUCTOR, 'register')):
                if pattern.match(line) and (number, role) not in starts:
                    problems.append(f'{source_map["outputs"][index]}:{number}: no {role} span: {line.strip()[:60]!r}')

    # the names in a body that refer to a register or a type have a reference span (a template's own
    # text, such as a Goal that repeats a body, has none)
    references = {(span['output'], span['start']['line'], span['start']['column'])
                  for span in source_map['spans'] if span['role'] == 'reference'}
    for index, lines in enumerate(outputs):
        if lines is None:
            continue
        for number, line in enumerate(lines, start=1):
            for what, pattern in REFERENCING:
                for use in pattern.finditer(line):
                    at_use = (number, use.start(1))
                    in_body = any(position(body['start']) <= at_use < position(body['end']) for body in bodies.get(index, []))
                    if in_body and (index, number, use.start(1)) not in references:
                        problems.append(f'{source_map["outputs"][index]}:{number}: no reference span for the {what}: '
                                        f'{use.group(0).decode(errors="replace")!r}')

    return problems


def main(arguments):
    if not arguments:
        print(__doc__, file=sys.stderr)
        return 2
    failed = False
    for directory in arguments:
        problems = check(directory)
        if not (Path(directory) / MAP_NAME).exists():
            print(f'{directory}: no {MAP_NAME}')
            failed = True
        for problem in problems:
            print(f'{directory}: {problem}')
        failed = failed or bool(problems)
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
