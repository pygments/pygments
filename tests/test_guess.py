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
    find_lexer_class_for_filename,
    get_lexer_by_name,
    get_lexer_for_filename,
    guess_lexer,
    guess_lexer_for_filename,
)
from pygments.lexers.basic import CbmBasicV2Lexer
from pygments.lexers.ecl import ECLLexer
from pygments.lexers.idl import IDLLexer
from pygments.lexers.redis import RedisLexer
from pygments.lexers.scdoc import ScdocLexer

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


@pytest.mark.parametrize(('filename', 'alias'), [
    ('src/.py', 'python'),                # '*' can match an empty stem
    ('templates/page.html.j2', 'html+django'),
    ('Dockerfile', 'docker'),             # exact basename
    ('not.Dockerfile', None),             # same suffix as an exact basename
    ('demo.xbm', 'c'),                    # character class in the suffix
    ('Kconfig.board', 'kconfig'),         # wildcard spanning a dot
    ('py', None),                         # '*.py' needs a literal dot
    ('/etc/bash.bashrc', 'bash'),         # Debian's system-wide bashrc
    ('.bash_profile', 'bash'),
    ('.bash_logout', 'bash'),
])
def test_find_lexer_by_filename_pattern(filename, alias):
    expected = find_lexer_class_by_name(alias) if alias else None
    assert find_lexer_class_for_filename(filename) is expected


@pytest.mark.parametrize(('code', 'alias'), [
    ('#!/usr/bin/python3\n', 'python'),
    ('all: $(OBJECTS)\n', 'make'),
])
def test_find_lexer_by_filename_with_competing_patterns(code, alias):
    # Makefile.* and *.py must both participate in content-based ranking.
    assert find_lexer_class_for_filename('Makefile.py', code) is find_lexer_class_by_name(alias)


@pytest.mark.skip(reason="This is identified as T-SQL")
def test_guess_lexer_fsharp():
    lx = guess_lexer(get_input('fsharp', 'Deflate.fs'))
    assert lx.__class__.__name__ == 'FSharpLexer'


def test_guess_lexer_brainfuck():
    lx = guess_lexer('>>[-]<<[->>+<<]')
    assert lx.__class__.__name__ == 'BrainfuckLexer'


@pytest.mark.parametrize('header', ['#compdef xcodebuild', '#compdef\t-k complete-word ^X'])
def test_guess_zsh_completion(header):
    lexer = guess_lexer(f'{header}\n_arguments "*:file:_files"\n')
    assert type(lexer) is find_lexer_class_by_name('zsh')


@pytest.mark.parametrize('text', ['#compdefinition xcodebuild', '# comment\n#compdef xcodebuild'])
def test_zsh_completion_requires_initial_directive(text):
    assert not get_lexer_by_name('zsh').analyse_text(text)


def test_guess_lexer_hlsl():
    assert guess_lexer(get_input('hlsl', 'example.hlsl')).name == 'HLSL'
    assert guess_lexer(
        '[NUMTHREADS(GROUP_SIZE, 1, 1)]\nvoid run(uint3 id : sv_groupid) {}'
    ).name == 'HLSL'


@pytest.mark.parametrize('text', [
    '[numthreads(8, 1, 1)]\nsemantic: SV_DispatchThreadID',
    "SELECT '[numthreads(8, 1, 1)]' AS attribute, ': SV_GroupIndex' AS semantic;",
    '-- [numthreads(8, 1, 1)]\n-- semantic: SV_GroupID\nSELECT 42;',
    '[numthreads(8, 1, 1)]\nvoid run() {}\n// semantic: SV_GroupIndex',
    'class T {\n [NumThreads(8,1,1)]\n void Run(uint id /* semantic: SV_GroupID */) {}\n}',
])
def test_hlsl_does_not_guess_from_unrelated_names(text):
    assert get_lexer_by_name('hlsl').analyse_text(text) == 0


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


def test_fasta_analyse_text():
    analyse = get_lexer_by_name('fasta').analyse_text
    assert analyse('>seq description\nACGTNN--\n>other\nMELK*\n') == 0.1
    assert analyse('> quoted text\nordinary prose\n') == 0.0
    assert analyse('>seq\nnot a sequence!\n') == 0.0
    assert analyse('>seq\n') == 0.0


@pytest.mark.parametrize(
    'filename, code, expected',
    [
        # Both lexers claim "*.pl", so only analyse_text() can tell them apart.
        ('example.pl', "#!/usr/bin/perl\nprint 'Hello';\n", 'PerlLexer'),
        # Likewise for "*.bas".
        ('example.bas', '10 PRINT "HELLO"\n20 GOTO 10\n', 'CbmBasicV2Lexer'),
    ],
)
def test_lexer_for_filename_bytes_code(filename, code, expected):
    """The *code* argument of the filename based lexer APIs may be given as
    bytes.  It must be decoded before it reaches ``analyse_text()``, which
    always expects a string, otherwise content based disambiguation silently
    stops working.
    """
    assert get_lexer_for_filename(filename, code).__class__.__name__ == expected
    assert get_lexer_for_filename(filename, code.encode()).__class__.__name__ == expected
    assert find_lexer_class_for_filename(filename, code.encode()).__name__ == expected


@pytest.mark.parametrize(
    'filename, code, expected',
    [
        ('_form.html.erb', '<ul>\n<% @items.each do |i| %>\n<li><%= i %></li>\n<% end %>\n</ul>\n',
         'RhtmlLexer'),
        ('feed.xml.erb', '<feed><title><%= @t %></title></feed>\n', 'XmlErbLexer'),
        ('style.css.erb', 'body { color: <%= @color %>; }\n', 'CssErbLexer'),
        ('app.js.erb', 'var x = <%= @data.to_json %>;\n', 'JavascriptErbLexer'),
    ],
)
def test_erb_file_names(filename, code, expected):
    """The file name names the language around the ERB tags."""
    assert get_lexer_for_filename(filename).__class__.__name__ == expected
    assert get_lexer_for_filename(filename, code).__class__.__name__ == expected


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


def test_guess_lexer_redis():
    session = '127.0.0.1:6379> SET k v\nOK\n'
    assert RedisLexer.analyse_text(session) > 0
    chat = '12:30> good morning\n12:31> how are you\n'
    assert RedisLexer.analyse_text(chat) == 0
    assert guess_lexer(chat).name != 'Redis'


def test_objc_file():
    lx = guess_lexer(get_input('objective-c', 'objc_example.m'))
    assert lx.__class__.__name__ == 'ObjectiveCLexer'


def test_mumps_file():
    lx = guess_lexer(get_input('mumps', 'EXAMPLE.m'))
    assert lx.__class__.__name__ == 'MumpsLexer'


@pytest.mark.parametrize('text', [
    '',
    'some_underlined_text',
    '*bold* _underlined_',
    'tool(0)\n_underlined_',
    'tool(8)\n*bold*',
    'tool(1) trailing text\n_underlined_',
    '\ntool(1)\n_underlined_',
])
def test_scdoc_needs_a_preamble(text):
    assert ScdocLexer.analyse_text(text) == 0


@pytest.mark.parametrize('text, score', [
    ('tool(1)', 0.5),
    ('tool(7) "left footer"\n*bold*', 0.51),
    ('tool(1) "left footer" "center header"\n_underlined_', 0.51),
    ('tool(1)\n*bold* _underlined_', 0.52),
])
def test_scdoc_preamble_confidence(text, score):
    assert ScdocLexer.analyse_text(text) == pytest.approx(score)
    assert isinstance(guess_lexer(text), ScdocLexer)


def test_python_underscore_is_not_scdoc():
    text = 'def my_func(param1, param2):\n  print(f"{param1} {param2}")'
    assert not isinstance(guess_lexer(text), ScdocLexer)


def test_guess_python_function_header():
    text = 'def my_func(param1, param2):\n  print(f"{param1} {param2}")'
    assert guess_lexer(text).name == 'Python'


def test_pro_file_of_idl_is_not_prolog():
    text = ('pro hello, x\n'
            '  compile_opt idl2\n'
            '  print, x\n'
            'end\n')
    assert isinstance(get_lexer_for_filename('hello.pro', text), IDLLexer)
    assert isinstance(guess_lexer_for_filename('hello.pro', text), IDLLexer)


def test_pro_file_of_prolog_is_not_idl():
    text = 'parent(X, Y) :- father(X, Y).\nprofile(a).\n'
    assert not isinstance(get_lexer_for_filename('family.pro', text), IDLLexer)
    assert IDLLexer.analyse_text('program foo\nfunction foo(x)\n  pro = 1\n') == 0


@pytest.mark.parametrize('shebang, name', [
    ('#!/usr/bin/env lua', 'Lua'),
    ('#!/usr/bin/lua5.4', 'Lua'),
    ('#!/usr/bin/env luajit', 'Lua'),
    ('#!/usr/bin/env moon', 'MoonScript'),
])
def test_guess_lua_shebang(shebang, name):
    assert guess_lexer(f'{shebang}\nprint(1)\n').name == name


def test_guess_lua_vim_modeline():
    text = "local foo = 'bar'\n-- vim: set syntax=lua:\n"
    assert guess_lexer(text).name == 'Lua'
