"""
    Pygments basic API tests
    ~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import time
from pathlib import Path

import pytest

from pygments.lexers import (
    _fn_matches,
    find_lexer_class_by_name,
    get_lexer_by_name,
    get_lexer_for_filename,
    guess_lexer,
    guess_lexer_for_filename,
)
from pygments.lexers.basic import CbmBasicV2Lexer
from pygments.lexers.ecl import ECLLexer

TESTDIR = Path(__file__).resolve().parent

ANTLR_TARGETS = [
    ('antlr-cpp', 'C'),
    ('antlr-objc', 'ObjC'),
    ('antlr-csharp', 'CSharp2'),
    ('antlr-python', 'Python'),
    ('antlr-java', 'Java'),
    ('antlr-ruby', 'Ruby'),
    ('antlr-perl', 'Perl5'),
    ('antlr-actionscript', 'ActionScript'),
]


def antlr_grammar(target=None):
    text = 'grammar T;\n'
    if target is not None:
        text += f'options {{\n    language = {target};\n}}\n'
    return text


@pytest.mark.parametrize('alias,target', [('antlr', None), *ANTLR_TARGETS])
def test_antlr_analyse_text(alias, target):
    expected = 0.9 if alias == 'antlr-java' else 1.0
    assert get_lexer_by_name(alias).analyse_text(antlr_grammar(target)) == expected
    assert get_lexer_by_name(alias).analyse_text('plain text') == 0.0
    assert get_lexer_by_name(alias).analyse_text('options {\n language = Python;\n}\n') == 0.0
    if target is not None and alias != 'antlr-java':
        assert get_lexer_by_name(alias).analyse_text(antlr_grammar()) == 0.0


@pytest.mark.parametrize('alias,target', ANTLR_TARGETS)
@pytest.mark.parametrize('select', [get_lexer_for_filename, guess_lexer_for_filename])
def test_antlr_target_filename_selection(alias, target, select):
    lexer = select('sample.g', antlr_grammar(target))
    assert type(lexer) is type(get_lexer_by_name(alias))


def get_input(lexer, filename):
    return Path(TESTDIR, 'examplefiles', lexer, filename).read_text(encoding='utf-8')


@pytest.mark.skip(reason="This is identified as T-SQL")
def test_guess_lexer_fsharp():
    lx = guess_lexer(get_input('fsharp', 'Deflate.fs'))
    assert lx.__class__.__name__ == 'FSharpLexer'


def test_guess_lexer_brainfuck():
    lx = guess_lexer('>>[-]<<[->>+<<]')
    assert lx.__class__.__name__ == 'BrainfuckLexer'


def test_guess_lexer_singularity():
    lx = guess_lexer(get_input('singularity', 'Singularity'))
    assert lx.__class__.__name__ == 'SingularityLexer'


@pytest.mark.skip(reason="This is identified as MIME")
def test_guess_lexer_matlab():
    lx = guess_lexer(r'A \ B')
    assert lx.__class__.__name__ == 'OctaveLexer'


@pytest.mark.skip(reason="This is identified as Python")
def test_guess_lexer_hybris():
    lx = guess_lexer(get_input('hybris', 'hybris_File.hy'))
    assert lx.__class__.__name__ == 'HybrisLexer'


def test_guess_lexer_forth():
    lx = guess_lexer(get_input('forth', 'demo.frt'))
    assert lx.__class__.__name__ == 'ForthLexer'


def test_guess_lexer_modula2():
    lx = guess_lexer(get_input('modula2', 'modula2_test_cases.def'))
    assert lx.__class__.__name__ == 'Modula2Lexer'


def test_guess_lexer_unicon():
    lx = guess_lexer(get_input('unicon', 'example.icn'))
    assert lx.__class__.__name__ == 'UcodeLexer'


def test_guess_lexer_ezhil():
    lx = guess_lexer(get_input('ezhil', 'ezhil_primefactors.n'))
    assert lx.__class__.__name__ == 'EzhilLexer'


def test_guess_lexer_gdscript():
    lx = guess_lexer(get_input('gdscript', 'gdscript_example.gd'))
    assert lx.__class__.__name__ == 'GDScriptLexer'


def test_guess_lexer_gap():
    lx = guess_lexer(get_input('gap', 'example.gd'))
    assert lx.__class__.__name__ == 'GAPLexer'
    lx = guess_lexer(get_input('gap', 'example.gi'))
    assert lx.__class__.__name__ == 'GAPLexer'


@pytest.mark.parametrize('text, lexer_name', [
    ('#!/usr/bin/env python\nprint(1)\n', 'PythonLexer'),
    ('<?xml version="1.0"?>\n<a/>\n', 'XmlLexer'),
])
def test_guess_lexer_ignores_bom(text, lexer_name):
    for data in (text, '\ufeff' + text, text.encode('utf-8-sig')):
        assert guess_lexer(data).__class__.__name__ == lexer_name


def test_guess_lexer_easytrieve():
    lx = guess_lexer(get_input('easytrieve', 'example.ezt'))
    assert lx.__class__.__name__ == 'EasytrieveLexer'
    lx = guess_lexer(get_input('easytrieve', 'example.mac'))
    assert lx.__class__.__name__ == 'EasytrieveLexer'


def test_guess_lexer_jcl():
    lx = guess_lexer(get_input('jcl', 'example.jcl'))
    assert lx.__class__.__name__ == 'JclLexer'


def test_guess_lexer_rexx():
    lx = guess_lexer(get_input('rexx', 'example.rexx'))
    assert lx.__class__.__name__ == 'RexxLexer'


def test_inform6_can_guess_from_text():
    lx = get_lexer_by_name('inform6')
    assert lx.analyse_text('#origsource "x";') == 0.05
    assert lx.analyse_text('Constant Story "x";') == 0


def test_easytrieve_can_guess_from_text():
    lx = get_lexer_by_name('easytrieve')
    assert lx.analyse_text('MACRO')
    assert lx.analyse_text('\nMACRO')
    assert lx.analyse_text(' \nMACRO')
    assert lx.analyse_text(' \n MACRO')
    assert lx.analyse_text('*\nMACRO')
    assert lx.analyse_text('*\n *\n\n \n*\n MACRO')


def test_rexx_can_guess_from_text():
    lx = get_lexer_by_name('rexx')
    assert lx.analyse_text('/* */') == pytest.approx(0.01)
    assert lx.analyse_text('''/* Rexx */
            say "hello world"''') == pytest.approx(1.0)
    val = lx.analyse_text('/* */\n'
                          'hello:pRoceduRe\n'
                          '  say "hello world"')
    assert val > 0.5
    val = lx.analyse_text('''/* */
            if 1 > 0 then do
                say "ok"
            end
            else do
                say "huh?"
            end''')
    assert val > 0.2
    val = lx.analyse_text('''/* */
            greeting = "hello world!"
            parse value greeting "hello" name "!"
            say name''')
    assert val > 0.2


def test_guess_cmake_lexer_from_header():
    headers = [
        "CMAKE_MINIMUM_REQUIRED(VERSION 2.6 FATAL_ERROR)",
        "cmake_minimum_required(version 3.13)  # CMake version check",
        " CMAKE_MINIMUM_REQUIRED\t( VERSION 2.6 FATAL_ERROR ) ",
    ]
    for header in headers:
        code = '\n'.join([
            header,
            'project(example)',
            'set(CMAKE_CXX_STANDARD 14)',
            'set(SOURCE_FILES main.cpp)',
            'add_executable(example ${SOURCE_FILES})',
        ])
        lexer = guess_lexer(code)
        assert lexer.__class__.__name__ == 'CMakeLexer', \
            f"header must be detected as CMake: {header!r}"


def test_guess_c_lexer():
    code = '''
    #include <stdio.h>
    #include <stdlib.h>

    int main(void);

    int main(void) {
        uint8_t x = 42;
        uint8_t y = x + 1;

        /* exit 1 for success! */
        return 1;
    }
    '''
    lexer = guess_lexer(code)
    assert lexer.__class__.__name__ == 'CLexer'

def test_guess_carbon_lexer():
    code = '''
    package Sorting api;

    abstract class C {
      var a: i32;
    }

    base class B {
      var value_b: i32;
    }

    impl JustX as X {}
    '''
    lexer = guess_lexer(code)
    assert lexer.__class__.__name__ == 'CarbonLexer'

def test_cbmbasicv2_analyse_text():
    text = "10 PRINT \"PART 1\""
    res = CbmBasicV2Lexer.analyse_text(text)
    assert res == 0.2


def test_ecl_analyze_text():
    text = r"""
            STRING  ABC -> size32_t lenAbc, const char * abc;
            """
    res = ECLLexer.analyse_text(text)
    assert res == 0.01


@pytest.mark.parametrize("text", ["\n" * 40000, "\n " * 40000, " " * 100000],
                         ids=["newlines", "indented-lines", "spaces"])
def test_guess_lexer_whitespace_is_fast(text):
    # Several analyse_text() heuristics used to scan for leading whitespace
    # in a way that was quadratic in the number of blank lines.
    start = time.time()
    guess_lexer(text)
    # Generous limit to avoid false positives when starved for CPU time.
    assert time.time() - start < 10


def iter_fixture_dir(sub_dir):
    """Returns the sub-directories in any of the examplefiles/"snippets" fixture directory."""
    for dir in Path(TESTDIR, sub_dir).iterdir():
        # Only keep directories that are not special.
        if (
            dir.is_dir()
            and not dir.name.startswith("__")
            and not dir.name.startswith(".")
        ):
            yield dir


@pytest.mark.parametrize("sub_dir", ["examplefiles", "snippets"])
def test_lexer_fixtures(sub_dir):
    """Check that example files and snippets fixtures are in a directory named after a lexer alias."""
    for dir in iter_fixture_dir(sub_dir):
        assert find_lexer_class_by_name(
            dir.name
        ), f"Alias {dir.name} not found in pygments"


def all_example_files():
    example_files = []
    for dir in iter_fixture_dir("examplefiles"):
        for f in dir.iterdir():
            if f.is_file() and f.suffix != ".output":
                # XXX Skip the srcinfo directory, whose example files are not strictly named ".SRCINFO".
                marks = []
                if dir.name == "srcinfo":
                    marks = [
                        pytest.mark.skip(
                            reason="Example file not strictly named '.SRCINFO'"
                        )
                    ]

                example_files.append(
                    pytest.param(f, id=f"{f.parent.name}/{f.name}", marks=marks)
                )

    return example_files


@pytest.mark.parametrize("example_file", all_example_files())
def test_filename_matching(example_file):
    """Check that each example file is correctly identified by its lexer from its filename pattern."""
    # Example files are stored in subdirectories named after the lexer alias.
    alias = example_file.parent.name
    klass = find_lexer_class_by_name(alias)

    # If the class defines no filename patterns, we can't check anything.
    if not klass.filenames:
        return

    matches = []
    for pattern in klass.filenames:
        if _fn_matches(example_file.name, pattern):
            matches.append(pattern)

    assert matches, f"No {klass.filenames} patterns matches {example_file.name!r}"


def test_cangjie_analyse_text():
    lx = get_lexer_by_name('cangjie')
    gates = [
        'func add(a: Int64): Int64 {\n    a\n}\n',
        'macro package demo\n',
        'let x: IntNative = 1\n',
        'let values: VArray<Int64, $3> = values\n',
        'prop count: Int64\n',
        'class Dog <: Animal {}\n',
    ]
    for gate in gates:
        score = lx.analyse_text(gate)
        assert 0.0 < score <= 1.0

    assert lx.analyse_text('plain text') == 0.0
    assert lx.analyse_text('x = 1\n') == 0.0

    negatives = [
        'fn main() { let x = 1; println!("{}", x); }\n',
        'package main\n\nimport "fmt"\n\nfunc main() {\n\tx := 1\n\tfmt.Println(x)\n}\n',
        'const count = 3;\nlet label = `count: ${count}`;\nconsole.log(label);\n',
        'let x: Int = 1\nfunc greet(name: String) -> String {\n  return name\n}\n',
        'fun main() {\n    val x = 1\n    println(x)\n}\n',
    ]
    for text in negatives:
        assert lx.analyse_text(text) == 0.0
        assert guess_lexer(text).__class__.__name__ != 'CangjieLexer'

    previous_matches = [
        ('swift', 'test.swift'),
        ('scheme', 'boot-9.scm'),
        ('nit', 'all.nit'),
        ('freefem', 'freefem.edp'),
        ('emacs', 'subr.el'),
        ('cr', 'test.cr'),
        ('scala', 'declarations.scala'),
        ('gdscript', 'gdscript_example.gd'),
    ]
    for lexer_dir, filename in previous_matches:
        text = get_input(lexer_dir, filename)
        assert lx.analyse_text(text) == 0.0
        assert guess_lexer(text).__class__.__name__ != 'CangjieLexer'

    for path in Path(TESTDIR, 'examplefiles', 'cangjie').glob('*.cj'):
        assert lx.analyse_text(path.read_text(encoding='utf-8')) > 0.0


def test_cangjie_analyse_text_valid_syntax():
    lx = get_lexer_by_name('cangjie')
    snippets = [
        'main() {\n    println("hello")\n}\n',
        'main(args: Array<String>): Int64 {\n    return 0\n}\n',
        'func identity<T>(value: T): T {\n    value\n}\n',
        'func compare<T>(a: T, b: T): Int64 where T <: Comparable<T> {\n    0\n}\n',
        'func 加法(左: Int64, 右: Int64): Int64 {\n    左 + 右\n}\n',
        'prop 值: Int64\n',
        'class 子类 <: 基类 {}\n',
        'operator func +(a: Int64): Int64 {\n    a\n}\n',
    ]
    # An untyped declaration such as `func helper() {}` is valid Cangjie but
    # indistinguishable from Go or Swift until another Cangjie-specific
    # construct appears, so it intentionally remains gated out.
    for snippet in snippets:
        assert lx.analyse_text(snippet) > 0.0


def test_objc_file():
    lx = guess_lexer(get_input('objective-c', 'objc_example.m'))
    assert lx.__class__.__name__ == 'ObjectiveCLexer'


def test_mumps_file():
    lx = guess_lexer(get_input('mumps', 'EXAMPLE.m'))
    assert lx.__class__.__name__ == 'MumpsLexer'
