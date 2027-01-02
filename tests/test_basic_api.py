"""
    Pygments basic API tests
    ~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import inspect
import pathlib
import random
from io import StringIO, BytesIO
from os import path
import re

import pytest

from pygments import lexers, formatters, plugin, lex, format, __version__
from pygments.token import _TokenType, Error, Name, Text, Token, Whitespace
from pygments.lexer import RegexLexer
from pygments.style import Style
from pygments.formatter import Formatter
from pygments.formatters.img import FontNotFound
from pygments.lexers import LEXERS
from pygments.util import ClassNotFound

TESTDIR = path.dirname(path.abspath(__file__))
TESTFILE = path.join(TESTDIR, 'test_basic_api.py')

test_content = [chr(i) for i in range(33, 128)] * 5
random.shuffle(test_content)
test_content = ''.join(test_content) + '\n'


@pytest.mark.parametrize('name', lexers.LEXERS)
def test_lexer_instantiate_all(name):
    # instantiate every lexer, to see if the token type defs are correct
    getattr(lexers, name)


@pytest.mark.parametrize('option', ['encoding', 'inencoding'])
@pytest.mark.parametrize('encoding', ['guess', 'chardet'])
def test_guess_lexer_with_pseudo_encoding(option, encoding):
    if encoding == 'chardet':
        pytest.importorskip('chardet')
    code = '#!/usr/bin/perl\n# música\n'.encode()
    lexer = lexers.guess_lexer(code, **{option: encoding})
    assert isinstance(lexer, lexers.PerlLexer)


def test_lexer_chardet_encoding():
    pytest.importorskip('chardet')
    lexer = lexers.PythonLexer(encoding='chardet')
    assert ''.join(v for _, v in lexer.get_tokens(b'x = 1\n')) == 'x = 1\n'


major, minor, micro = (int(x) for x in __version__.split("."))

@pytest.mark.parametrize('cls', tuple(lexers._iter_lexerclasses(plugins=False)))
def test_lexer_classes(cls):
    # test that every lexer class has the correct public API
    assert isinstance(cls.name, str)
    for attr in 'aliases', 'filenames', 'alias_filenames', 'mimetypes':
        assert hasattr(cls, attr)
        assert isinstance(getattr(cls, attr), list), \
            f"{cls}: {attr} attribute wrong"
    # `get_lexer_for_mimetype` ignores the case of the requested MIME type
    assert all(mime == mime.lower() for mime in cls.mimetypes), \
        f"{cls}: mimetypes must be lowercase"
    assert isinstance(cls.url, str), \
        (f"Lexer class {cls.__name__} is missing the `url` attribute. "
         "Please add it to provide a link to the language's homepage "
         "for the Pygments documentation (or set it to an empty "
         "string if this doesn't make sense for the lexer).")
    assert isinstance(cls.version_added, str), \
        (f"Lexer class {cls.__name__} is missing the `version_added` attribute. "
         f"Please add `version_added = '{major}.{minor+1}'` to the class definition.")
    if cls.version_added:
        assert re.fullmatch(r"\d+\.\d+", cls.version_added), \
            (f"Lexer class {cls.__name__} has a wrong version_added attribute. "
             "It should be a version number like <major>.<minor> (but not "
             "<major>.<minor>.<micro>).")
    if cls._example is not None:
        assert isinstance(cls._example, str)
        p = pathlib.Path(path.join(TESTDIR, "examplefiles", cls._example))
        assert p.is_file(), f"Example file {p} not found"
        assert p.parent.name in cls.aliases, f"Example file {p} not in alias directory"
    # `make_analysator` calls `analyse_text(text)` and turns any exception into
    # a score of 0, so an analyser that also declares `self` would silently
    # never score anything.
    assert len(inspect.signature(cls.analyse_text).parameters) == 1, \
        f"{cls.__name__}.analyse_text must take only the text, not `self`"
    result = cls.analyse_text("abc")
    assert isinstance(result, float) and 0.0 <= result <= 1.0
    result = cls.analyse_text(".abc")
    assert isinstance(result, float) and 0.0 <= result <= 1.0

    assert all(al.lower() == al for al in cls.aliases)

    if issubclass(cls, RegexLexer):
        cls(opt1="val1", opt2="val2") # should not raise
        if not hasattr(cls, '_tokens'):
            # if there's no "_tokens", the lexer has to be one with
            # multiple tokendef variants
            assert cls.token_variants
            for variant in cls.tokens:
                assert 'root' in cls.tokens[variant]
        else:
            assert 'root' in cls._tokens, \
                   f'{cls} has no root state'


def test_lexer_metadata_uniqueness():
    """Check there is no overlapping metadata between lexers."""
    # Build reverse indexes for each metadata type.
    name_index = {}
    alias_index = {}
    mimetype_index = {}
    for class_name, (_, name, aliases, _, mimetypes) in LEXERS.items():
        name_index.setdefault(name, []).append(class_name)
        for alias in aliases:
            alias_index.setdefault(alias, []).append(class_name)
        for mimetype in mimetypes:
            mimetype_index.setdefault(mimetype, []).append(class_name)

    # Check that each metadata is unique.
    for class_name, (_, name, aliases, _, mimetypes) in LEXERS.items():
        assert (
            len(name_index[name]) == 1
        ), f"Name {name} is not unique: {name_index[name]}"
        for alias in aliases:
            assert (
                len(alias_index[alias]) == 1
            ), f"Alias {alias} is not unique: {alias_index[alias]}"
        for mimetype in mimetypes:
            assert (
                len(mimetype_index[mimetype]) == 1
            ), f"Mimetype {mimetype} is not unique: {mimetype_index[mimetype]}"


@pytest.mark.parametrize("cls", tuple(lexers._iter_lexerclasses(plugins=False)))
def test_random_input(cls):
    inst = cls()
    try:
        tokens = list(inst.get_tokens(test_content))
    except KeyboardInterrupt:
        raise KeyboardInterrupt(
            f'interrupted {cls.__name__}.get_tokens(): test_content={test_content!r}')
    txt = ""
    for token in tokens:
        assert isinstance(token, tuple)
        assert isinstance(token[0], _TokenType)
        assert isinstance(token[1], str)
        txt += token[1]
    assert txt == test_content, f"{cls.name} lexer roundtrip failed: {test_content!r} != {txt!r}"


# The lexers that split the text into lines themselves.
@pytest.mark.parametrize('name', [
    'BashSessionLexer', 'DylanConsoleLexer', 'ElixirConsoleLexer',
    'ErlangShellLexer', 'JuliaConsoleLexer', 'LiterateAgdaLexer',
    'LiterateHaskellLexer',
    'MatlabSessionLexer', 'MSDOSSessionLexer', 'NodeConsoleLexer',
    'PostgresConsoleLexer', 'PowerShellSessionLexer', 'PsyshConsoleLexer',
    'PythonConsoleLexer', 'Python2TracebackLexer', 'PythonTracebackLexer',
    'RConsoleLexer', 'RubyConsoleLexer', 'SqliteConsoleLexer',
    'TcshSessionLexer',
])
def test_last_line_without_newline(name):
    cls = getattr(lexers, name)
    examples = pathlib.Path(TESTDIR, 'examplefiles')
    if cls._example:
        files = [examples / cls._example]
    else:
        files = [f for alias in cls.aliases
                 for f in sorted((examples / alias).glob('*'))
                 if f.suffix != '.output']
    assert files
    for file in files:
        text = file.read_text(encoding='utf-8').rstrip('\n')
        tokens = cls(ensurenl=False).get_tokens_unprocessed(text)
        assert ''.join(v for _, _, v in tokens) == text, file.name


@pytest.mark.parametrize('name', ['PythonTracebackLexer',
                                  'Python2TracebackLexer'])
@pytest.mark.parametrize('text', [
    # a "File" line at the end of the text made the Python 3 lexer loop
    '  File "x.py", line 3',
    'Traceback (most recent call last):\n  File "x.py", line 3, in f',
    'Traceback (most recent call last):\n  File "x.py", line 3, in f\n    code',
    'Traceback (most recent call last):\n  File "x.py", line 3, in f\n    code'
    '\nValueError',
    'Traceback (most recent call last):\n  File "x.py", line 3, in f\n    code'
    '\nValueError: bad value',
    'Traceback (most recent call last):',
])
def test_traceback_at_the_end_of_the_text(name, text):
    tokens = list(getattr(lexers, name)(ensurenl=False)
                  .get_tokens_unprocessed(text))
    assert ''.join(v for _, _, v in tokens) == text
    assert Error not in [t for _, t, _ in tokens]


def test_error_location_at_the_end_of_the_text():
    text = ('Traceback (most recent call last):\n  File "x.py", line 3, in f'
            '\n    code\n    ^^^^')
    tokens = list(lexers.PythonTracebackLexer(ensurenl=False)
                  .get_tokens_unprocessed(text))
    assert ''.join(v for _, _, v in tokens) == text
    assert tokens[-1][1:] == (Token.Punctuation.Marker, '^^^^')


def test_python_console_traceback_at_the_end_of_the_text():
    text = '>>> :\n  File "<stdin>", line 1'
    tokens = list(lexers.PythonConsoleLexer(ensurenl=False)
                  .get_tokens_unprocessed(text))
    assert ''.join(v for _, _, v in tokens) == text


def test_raw_token_lexer_last_line_without_newline():
    tokens = list(lexers.RawTokenLexer().get_tokens_unprocessed(
        "Token.Name\t'a'\nToken.Text\t'b'"))
    assert [(t, v) for _, t, v in tokens] == [(Name, 'a'), (Text, 'b')]


def test_pony_comment_without_newline():
    text = '// \\nodoc\\'
    tokens = list(lexers.PonyLexer(ensurenl=False).get_tokens(text))
    assert tokens == [(Token.Comment.Single, text)]


@pytest.mark.parametrize('code', ['procedure i', 'function Foo',
                                  'class procedure A.B'])
def test_delphi_input_ends_after_function_name(code):
    tokens = list(lexers.DelphiLexer(ensurenl=False).get_tokens(code))
    assert ''.join(value for _, value in tokens) == code
    assert tokens[-1][0] is Name.Function


@pytest.mark.parametrize('cls', tuple(lexers._iter_lexerclasses(plugins=False)))
def test_lexer_options(cls):
    if cls.__name__ == 'RawTokenLexer':
        # this one is special
        return

    # test that the basic options work
    def ensure(tokens, output):
        concatenated = ''.join(token[1] for token in tokens)
        assert concatenated == output, \
            f'{cls}: {concatenated!r} != {output!r}'

    inst = cls(stripnl=False)
    ensure(inst.get_tokens('a\nb'), 'a\nb\n')
    ensure(inst.get_tokens('\n\n\n'), '\n\n\n')
    inst = cls(stripall=True)
    ensure(inst.get_tokens('   \n  b\n\n\n'), 'b\n')
    # some lexers require full lines in input
    if ('ConsoleLexer' not in cls.__name__ and
        'SessionLexer' not in cls.__name__ and
        not cls.__name__.startswith('Literate') and
        cls.__name__ not in ('ErlangShellLexer', 'RobotFrameworkLexer')):
        inst = cls(ensurenl=False)
        ensure(inst.get_tokens('a\nb'), 'a\nb')
        inst = cls(ensurenl=False, stripall=True)
        ensure(inst.get_tokens('a\nb\n\n'), 'a\nb')


def test_bom_removed_from_byte_string_input():
    # A UTF-8 BOM is part of the encoding, not of the source code, so it must
    # be removed for byte strings as well as for Unicode strings (the default
    # "guess" encoding is documented as doing BOM handling).
    text = 'x = 1\n'
    expected = list(lexers.PythonLexer().get_tokens(text))
    for options in ({}, {'encoding': 'guess'}, {'inencoding': 'guess'}):
        lexer = lexers.PythonLexer(**options)
        tokens = list(lexer.get_tokens(text.encode('utf-8-sig')))
        assert tokens == expected, f'{options}: {tokens!r} != {expected!r}'
        assert '\ufeff' not in ''.join(value for _, value in tokens)


def test_get_lexers():
    # test that the lexers functions work
    for func, args in [(lexers.get_lexer_by_name, ("python",)),
                       (lexers.get_lexer_for_filename, ("test.py",)),
                       (lexers.get_lexer_for_mimetype, ("text/x-python",)),
                       (lexers.guess_lexer, ("#!/usr/bin/python3 -O\nprint",)),
                       (lexers.guess_lexer_for_filename, ("a.py", "<%= @foo %>"))
                       ]:
        x = func(opt='val', *args)
        assert isinstance(x, lexers.PythonLexer)
        assert x.options["opt"] == "val"

    for cls, (_, lname, aliases, _, mimetypes) in lexers.LEXERS.items():
        assert cls == lexers.find_lexer_class(lname).__name__

        for alias in aliases:
            assert cls == lexers.get_lexer_by_name(alias).__class__.__name__

        for mimetype in mimetypes:
            assert cls == lexers.get_lexer_for_mimetype(mimetype).__class__.__name__

    try:
        lexers.get_lexer_by_name(None)
    except ClassNotFound:
        pass
    else:
        raise Exception


@pytest.mark.parametrize('mimetype, lexer_class', [
    ('application/json', lexers.JsonLexer),
    ('Application/JSON', lexers.JsonLexer),
    ('text/S', lexers.SLexer),
    ('TEXT/X-R', lexers.SLexer),
])
def test_get_lexer_for_mimetype_case_insensitive(mimetype, lexer_class):
    lexer = lexers.get_lexer_for_mimetype(mimetype, opt='val')
    assert isinstance(lexer, lexer_class)
    assert lexer.options['opt'] == 'val'


@pytest.mark.parametrize('mimetype', [
    'application/x-case-test', 'Application/X-CASE-Test',
])
def test_get_plugin_lexer_for_mimetype_case_insensitive(monkeypatch, mimetype):
    class PluginLexer(RegexLexer):
        mimetypes = ['application/x-case-test']
        tokens = {'root': [(r'.+', Text)]}

    class PluginEntryPoint:
        def load(self):
            return PluginLexer

    monkeypatch.setattr(plugin, 'iter_entry_points', lambda group: [PluginEntryPoint()])
    lexer = lexers.get_lexer_for_mimetype(mimetype, opt='val')
    assert isinstance(lexer, PluginLexer)
    assert lexer.options['opt'] == 'val'


def test_get_lexer_for_mimetype_unknown():
    # the error shows the MIME type as it was requested
    with pytest.raises(ClassNotFound, match="'Application/X-Unknown'"):
        lexers.get_lexer_for_mimetype('Application/X-Unknown')
    for not_a_string in (None, 123):
        with pytest.raises(ClassNotFound):
            lexers.get_lexer_for_mimetype(not_a_string)


@pytest.mark.parametrize('content_type', [
    'application/json', 'Application/JSON',
    'APPLICATION/JSON; charset=utf-8', 'Application/Problem+JSON',
])
def test_http_lexer_content_type_case_insensitive(content_type):
    message = (f'HTTP/1.1 200 OK\r\nContent-Type: {content_type}\r\n'
               '\r\n{"answer": 42}\r\n')
    tokens = list(lexers.HttpLexer().get_tokens(message))
    assert (Name.Tag, '"answer"') in tokens
    assert (Text, '{"answer": 42}\n') not in tokens


@pytest.mark.parametrize('cls', [getattr(formatters, name)
                                 for name in formatters.FORMATTERS])
def test_formatter_public_api(cls):
    # test that every formatter class has the correct public API
    ts = list(lexers.PythonLexer().get_tokens("def f(): pass"))
    string_out = StringIO()
    bytes_out = BytesIO()

    info = formatters.FORMATTERS[cls.__name__]
    assert len(info) == 5
    assert info[1], "missing formatter name"
    assert info[2], "missing formatter aliases"
    assert info[4], "missing formatter docstring"

    try:
        inst = cls(opt1="val1")
    except (ImportError, FontNotFound) as e:
        pytest.skip(str(e))

    try:
        inst.get_style_defs()
    except NotImplementedError:
        # may be raised by formatters for which it doesn't make sense
        pass

    if cls.unicodeoutput:
        inst.format(ts, string_out)
    else:
        inst.format(ts, bytes_out)


@pytest.mark.parametrize('cls', [getattr(formatters, name)
                                 for name in formatters.FORMATTERS])
@pytest.mark.parametrize('options', [
    {}, {'linenos': True}, {'linenos': True, 'wrap': 10}])
def test_formatter_reuse(cls, options):
    # a formatter that has formatted another text gives the same output as a
    # new one, also if that text did not end with a newline
    before = list(lexers.PythonLexer(ensurenl=False).get_tokens(
        'x = [1,\n     2]\nprint("a long line to wrap")'))
    tokens = list(lexers.PythonLexer().get_tokens('def f():\n    pass\n'))
    try:
        reused = cls(**options)
        expected = format(tokens, cls(**options))
    except (ImportError, FontNotFound) as e:
        pytest.skip(str(e))

    format(before, reused)
    assert format(tokens, reused) == expected


def test_formatter_encodings():
    from pygments.formatters import HtmlFormatter

    # unicode output
    fmt = HtmlFormatter()
    tokens = [(Text, "ä")]
    out = format(tokens, fmt)
    assert isinstance(out, str)
    assert "ä" in out

    # encoding option
    fmt = HtmlFormatter(encoding="latin1")
    tokens = [(Text, "ä")]
    assert "ä".encode("latin1") in format(tokens, fmt)

    # encoding and outencoding option
    fmt = HtmlFormatter(encoding="latin1", outencoding="utf8")
    tokens = [(Text, "ä")]
    assert "ä".encode() in format(tokens, fmt)


@pytest.mark.parametrize('cls', [getattr(formatters, name)
                                 for name in formatters.FORMATTERS])
def test_formatter_unicode_handling(cls):
    # test that the formatter supports encoding and Unicode
    tokens = list(lexers.PythonLexer(encoding='utf-8').
                  get_tokens("def f(): 'ä'"))

    try:
        inst = cls(encoding=None)
    except (ImportError, FontNotFound) as e:
        # some dependency or font not installed
        pytest.skip(str(e))

    if cls.name != 'Raw tokens':
        out = format(tokens, inst)
        if cls.unicodeoutput:
            assert isinstance(out, str), f'{cls}: {out!r}'

        inst = cls(encoding='utf-8')
        out = format(tokens, inst)
        assert isinstance(out, bytes), f'{cls}: {out!r}'
        # Cannot test for encoding, since formatters may have to escape
        # non-ASCII characters.
    else:
        inst = cls()
        out = format(tokens, inst)
        assert isinstance(out, bytes), f'{cls}: {out!r}'


class NonRgbColorsStyle(Style):
    background_color = 'transparent'
    highlight_color = 'var(--highlight)'
    line_number_color = 'ansired'
    line_number_background_color = 'calc(1)'
    line_number_special_color = '#abc'
    line_number_special_background_color = 'inherit'
    styles = {
        Token: 'transparent bg:var(--bg) border:ansiblue',
        Token.Keyword: 'calc(1) bg:transparent border:#0f0',
        Token.String: '#f00 bg:#0f0 border:transparent',
    }


@pytest.mark.parametrize('cls', [getattr(formatters, name)
                                 for name in formatters.FORMATTERS])
def test_formatter_non_rgb_style_colors(cls):
    # a style color can be a CSS value or an ANSI name; a formatter must cope
    # with it, either by passing it on or by ignoring it
    tokens = list(lexers.PythonLexer().get_tokens('def f():\n    return "x"\n'))
    try:
        inst = cls(style=NonRgbColorsStyle, linenos=True, hl_lines=[1])
    except (ImportError, FontNotFound) as e:
        pytest.skip(str(e))

    out = format(tokens, inst)
    if isinstance(out, str) and cls.__name__ not in ('HtmlFormatter',
                                                     'SvgFormatter'):
        assert 'var(' not in out
        assert 'calc(' not in out


def test_get_formatters():
    # test that the formatters functions work
    x = formatters.get_formatter_by_name("html", opt="val")
    assert isinstance(x, formatters.HtmlFormatter)
    assert x.options["opt"] == "val"

    x = formatters.get_formatter_for_filename("a.html", opt="val")
    assert isinstance(x, formatters.HtmlFormatter)
    assert x.options["opt"] == "val"


def test_styles():
    # minimal style test
    from pygments.formatters import HtmlFormatter
    HtmlFormatter(style="pastie")


def test_bare_class_handler():
    from pygments.formatters import HtmlFormatter
    from pygments.lexers import PythonLexer
    try:
        lex('test\n', PythonLexer)
    except TypeError as e:
        assert 'lex() argument must be a lexer instance' in str(e)
    else:
        assert False, 'nothing raised'
    try:
        format([], HtmlFormatter)
    except TypeError as e:
        assert 'format() argument must be a formatter instance' in str(e)
    else:
        assert False, 'nothing raised'

    # These cases should not trigger this heuristic.
    class BuggyLexer(RegexLexer):
        def get_tokens(self, text, extra_argument):
            pass
        tokens = {'root': []}
    try:
        list(lex('dummy', BuggyLexer()))
    except TypeError as e:
        assert 'lex() argument must be a lexer instance' not in str(e)
    else:
        assert False, 'no error raised by buggy lexer?'

    class BuggyFormatter(Formatter):
        def format(self, tokensource, outfile, extra_argument):
            pass
    try:
        format([], BuggyFormatter())
    except TypeError as e:
        assert 'format() argument must be a formatter instance' not in str(e)
    else:
        assert False, 'no error raised by buggy formatter?'

class TestFilters:

    def test_basic(self):
        filters_args = [
            ('whitespace', {'spaces': True, 'tabs': True, 'newlines': True}),
            ('whitespace', {'wstokentype': False, 'spaces': True}),
            ('highlight', {'names': ['isinstance', 'lexers', 'x']}),
            ('codetagify', {'codetags': 'API'}),
            ('keywordcase', {'case': 'capitalize'}),
            ('raiseonerror', {}),
            ('gobble', {'n': 4}),
            ('tokenmerge', {}),
            ('symbols', {'lang': 'isabelle'}),
        ]
        for x, args in filters_args:
            lx = lexers.PythonLexer()
            lx.add_filter(x, **args)
            # We don't read as binary and decode, but instead read as text, as
            # we need consistent line endings. Otherwise we'll get \r\n on
            # Windows
            with open(TESTFILE, encoding='utf-8') as fp:
                text = fp.read()
            tokens = list(lx.get_tokens(text))
            assert all(isinstance(t[1], str) for t in tokens), \
                f'{x} filter did not return Unicode'
            roundtext = ''.join([t[1] for t in tokens])
            if x not in ('whitespace', 'keywordcase', 'gobble'):
                # these filters change the text
                assert roundtext == text, \
                    f"lexer roundtrip with {x} filter failed"

    def test_raiseonerror(self):
        lx = lexers.PythonLexer()
        lx.add_filter('raiseonerror', excclass=RuntimeError)
        assert pytest.raises(RuntimeError, list, lx.get_tokens('$'))

    def test_whitespace(self):
        lx = lexers.PythonLexer()
        lx.add_filter('whitespace', spaces='%')
        with open(TESTFILE, 'rb') as fp:
            text = fp.read().decode('utf-8')
        lxtext = ''.join([t[1] for t in list(lx.get_tokens(text))])
        assert ' ' not in lxtext

    @pytest.mark.parametrize('option, expected', [
        ('false', 'a b\tc\n'),
        ('OFF', 'a b\tc\n'),
        ('no', 'a b\tc\n'),
        ('true', 'a·b»c¶\n'),
        ('0', 'a0b0c0\n'),
    ])
    def test_whitespace_string_options(self, option, expected):
        lx = lexers.TextLexer()
        lx.add_filter('whitespace', spaces=option, tabs=option,
                      newlines=option, tabsize=1)
        assert ''.join(value for _, value in lx.get_tokens('a b\tc\n')) == expected

    def test_whitespace_trailing(self):
        text = ' a b \t\n-c  \n'
        for lx in lexers.DiffLexer(), lexers.TextLexer():
            lx.add_filter('whitespace', spaces='%', tabs='>', tabsize=1,
                          trailing=True)
            lxtext = ''.join([t[1] for t in lx.get_tokens(text)])
            assert lxtext == ' a b%>\n-c%%\n'
        text_lexer = lx
        assert list(text_lexer.get_tokens(text)) == [
            (Text, ' a b'), (Whitespace, '%'), (Whitespace, '>'),
            (Whitespace, '\n'), (Text, '-c'), (Whitespace, '%'),
            (Whitespace, '%'), (Whitespace, '\n'),
        ]

    def test_keywordcase(self):
        lx = lexers.PythonLexer()
        lx.add_filter('keywordcase', case='capitalize')
        with open(TESTFILE, 'rb') as fp:
            text = fp.read().decode('utf-8')
        lxtext = ''.join([t[1] for t in list(lx.get_tokens(text))])
        assert 'Def' in lxtext and 'Class' in lxtext

    def test_codetag(self):
        lx = lexers.PythonLexer()
        lx.add_filter('codetagify')
        text = '# BUG: text'
        tokens = list(lx.get_tokens(text))
        assert '# ' == tokens[0][1]
        assert 'BUG' == tokens[1][1]

    def test_codetag_boundary(self):
        # ticket #368
        lx = lexers.PythonLexer()
        lx.add_filter('codetagify')
        text = '# DEBUG: text'
        tokens = list(lx.get_tokens(text))
        assert '# DEBUG: text' == tokens[0][1]

    def test_codetag_punctuation(self):
        # the longest tag wins, and a tag does not start after a word character
        lx = lexers.PythonLexer()
        lx.add_filter('codetagify', codetags=['TODO', 'TODO:', '@todo'])
        tokens = list(lx.get_tokens('# TODO:fix me@todo.org @todo'))
        assert [v for t, v in tokens if t is Token.Comment.Special] == \
            ['TODO:', '@todo']

    def test_codetag_empty(self):
        lx = lexers.PythonLexer()
        lx.add_filter('codetagify', codetags=[])
        assert Token.Comment.Special not in [t[0] for t in lx.get_tokens('# x')]

    def test_symbols(self):
        lx = lexers.IsabelleLexer()
        lx.add_filter('symbols')
        text = 'lemma "A \\<Longrightarrow> B"'
        tokens = list(lx.get_tokens(text))
        assert 'lemma' == tokens[0][1]
        assert 'A ' == tokens[3][1]
        assert '\U000027f9' == tokens[4][1]
