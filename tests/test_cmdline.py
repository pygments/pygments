"""
    Command line test
    ~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import io
import os
import re
import sys
import tempfile
from io import BytesIO
from os import path

import pytest
from pytest import raises

from pygments import cmdline, highlight

TESTDIR = path.dirname(path.abspath(__file__))
TESTFILE = path.join(TESTDIR, 'test_cmdline.py')

TESTCODE = '''\
def func(args):
    pass
'''


def _decode_output(text):
    try:
        return text.decode('utf-8')
    except UnicodeEncodeError:  # implicit encode on Python 2 with data loss
        return text


def run_cmdline(*args, **kwds):
    saved_stdin = sys.stdin
    saved_stdout = sys.stdout
    saved_stderr = sys.stderr
    stdin_buffer = BytesIO()
    stdout_buffer = BytesIO()
    stderr_buffer = BytesIO()
    new_stdin = sys.stdin = io.TextIOWrapper(stdin_buffer, 'utf-8')
    new_stdout = sys.stdout = io.TextIOWrapper(stdout_buffer, 'utf-8')
    new_stderr = sys.stderr = io.TextIOWrapper(stderr_buffer, 'utf-8')
    new_stdin.write(kwds.get('stdin', ''))
    new_stdin.seek(0, 0)
    try:
        ret = cmdline.main(['pygmentize'] + list(args))
    finally:
        sys.stdin = saved_stdin
        sys.stdout = saved_stdout
        sys.stderr = saved_stderr
    new_stdout.flush()
    new_stderr.flush()
    out, err = stdout_buffer.getvalue(), \
        stderr_buffer.getvalue()
    return (ret, _decode_output(out), _decode_output(err))


def check_success(*cmdline, **kwds):
    code, out, err = run_cmdline(*cmdline, **kwds)
    assert code == 0
    assert err == ''
    return out


def check_failure(*cmdline, **kwds):
    expected_code = kwds.pop('code', 1)
    try:
        code, out, err = run_cmdline(*cmdline, **kwds)
    except SystemExit as err:
        assert err.args[0] == expected_code
    else:
        assert code == expected_code
        assert out == ''
        return err


def test_normal():
    # test that cmdline gives the same output as library api
    from pygments.lexers import PythonLexer
    from pygments.formatters import HtmlFormatter
    filename = TESTFILE
    with open(filename, 'rb') as fp:
        code = fp.read()

    output = highlight(code, PythonLexer(), HtmlFormatter())

    o = check_success('-lpython', '-fhtml', filename)
    assert o == output


def test_stdin():
    o = check_success('-lpython', '-fhtml', stdin=TESTCODE)
    o = re.sub('<[^>]*>', '', o)
    # rstrip is necessary since HTML inserts a \n after the last </div>
    assert o.rstrip() == TESTCODE.rstrip()

    # guess if no lexer given
    o = check_success('-fhtml', stdin=TESTCODE)
    o = re.sub('<[^>]*>', '', o)
    # rstrip is necessary since HTML inserts a \n after the last </div>
    assert o.rstrip() == TESTCODE.rstrip()


def test_outfile():
    # test that output file works with and without encoding
    fd, name = tempfile.mkstemp()
    os.close(fd)
    for opts in [['-fhtml', '-o', name, TESTFILE],
                 ['-flatex', '-o', name, TESTFILE],
                 ['-fhtml', '-o', name, '-O', 'encoding=utf-8', TESTFILE]]:
        try:
            check_success(*opts)
        finally:
            os.unlink(name)


def test_load_from_file():
    lexer_file = os.path.join(TESTDIR, 'support', 'python_lexer.py')
    formatter_file = os.path.join(TESTDIR, 'support', 'html_formatter.py')

    # By default, use CustomLexer
    o = check_success('-l', lexer_file, '-f', 'html', '-x', stdin=TESTCODE)
    o = re.sub('<[^>]*>', '', o)
    # rstrip is necessary since HTML inserts a \n after the last </div>
    assert o.rstrip() == TESTCODE.rstrip()

    # If user specifies a name, use it
    o = check_success('-f', 'html', '-x', '-l',
                      lexer_file + ':LexerWrapper', stdin=TESTCODE)
    o = re.sub('<[^>]*>', '', o)
    # rstrip is necessary since HTML inserts a \n after the last </div>
    assert o.rstrip() == TESTCODE.rstrip()

    # Should also work for formatters
    o = check_success('-lpython', '-f',
                      formatter_file + ':HtmlFormatterWrapper',
                      '-x', stdin=TESTCODE)
    o = re.sub('<[^>]*>', '', o)
    # rstrip is necessary since HTML inserts a \n after the last </div>
    assert o.rstrip() == TESTCODE.rstrip()


def test_stream_opt():
    o = check_success('-lpython', '-s', '-fterminal', stdin=TESTCODE)
    o = re.sub(r'\x1b\[.*?m', '', o)
    assert o.replace('\r\n', '\n') == TESTCODE


@pytest.mark.parametrize('stdin_encoding, input_bytes, options, expected', [
    ('utf-8', 'hello\ncafé\n'.encode(), [], 'hello\ncafé\n'.encode()),
    ('ascii', 'hello\n日本語\n'.encode(), [], 'hello\n日本語\n'.encode()),
    ('ascii', b'hello\ncaf\xe9\n', [], 'hello\ncafé\n'.encode()),
    ('latin1', b'caf\xe9\n', [], 'café\n'.encode()),
    ('utf-8', b'caf\xe9\n', ['-O', 'inencoding=latin1'], b'caf\xe9\n'),
    ('utf-8', 'café\n'.encode(), ['-O', 'outencoding=latin1'], b'caf\xe9\n'),
    ('utf-8', b'caf\xe9\n', ['-O', 'encoding=latin1'], b'caf\xe9\n'),
    ('utf-8', '日本語\n'.encode(),
     ['-O', 'encoding=latin1,inencoding=utf-8,outencoding=utf-16le'],
     '日本語\n'.encode('utf-16le')),
])
def test_stream_outfile_encoding(tmp_path, monkeypatch, stdin_encoding,
                                input_bytes, options, expected):
    monkeypatch.setattr(sys, 'stdin',
                       io.TextIOWrapper(BytesIO(input_bytes), stdin_encoding))
    filename = tmp_path / 'stream.txt'
    ret = cmdline.main(['pygmentize', '-ltext', '-ftext', '-s',
                       '-o', str(filename), *options])
    assert ret == 0
    assert filename.read_bytes() == expected


def test_stream_html_outfile(tmp_path):
    filename = tmp_path / 'stream.html'
    text = '12:00 <alice> café\n12:01 <bob> 日本語\n'
    assert check_success('-lirc', '-fhtml', '-s', '-o', str(filename),
                         stdin=text) == ''
    output = filename.read_text(encoding='utf-8')
    assert 'café' in output
    assert '日本語' in output


def test_stream_raw_outfile(tmp_path):
    filename = tmp_path / 'stream.raw'
    assert check_success('-ltext', '-fraw', '-s', '-o', str(filename),
                         stdin='café\n') == ''
    assert filename.read_bytes() == b"Token.Text\t'caf\\xe9\\n'\n"


def test_h_opt():
    o = check_success('-h')
    assert 'usage:' in o


def test_L_opt():
    o = check_success('-L')
    assert 'Lexers' in o and 'Formatters' in o and 'Filters' in o and 'Styles' in o
    o = check_success('-L', 'lexer')
    assert 'Lexers' in o and 'Formatters' not in o
    check_success('-L', 'lexers')
    check_failure('-L', 'invalid-kind', code=2)


def test_O_opt():
    filename = TESTFILE
    o = check_success('-Ofull=1,linenos=true,foo=bar', '-fhtml', filename)
    assert '<html' in o
    assert 'class="linenos"' in o

    # "foobar" is invalid for a bool option
    e = check_failure('-Ostripnl=foobar', TESTFILE)
    assert 'Error: Invalid value' in e
    e = check_failure('-Ostripnl=foobar', '-lpy')
    assert 'Error: Invalid value' in e


def test_P_opt():
    filename = TESTFILE
    o = check_success('-Pfull', '-Ptitle=foo, bar=baz=,', '-fhtml', filename)
    assert '<title>foo, bar=baz=,</title>' in o


@pytest.mark.parametrize('command', ['a', 'ab', 'abc', 'π'])
@pytest.mark.parametrize('batches', [1, 2])
def test_node_console_escapeinside(command, batches):
    # gh-2666: escaped output stays before the comma, regardless of prompt length.
    source = (f'> {command}\n[ @\\textit{{1}}@, 2 ]\n') * batches
    output = check_success('-l', 'nodejsrepl', '-f', 'latex',
                           '-P', 'escapeinside=@@', stdin=source)

    expected = (r'\PY{p}{[}\PY{+w}{ }\PY{esc}{\textit{1}}\PY{p}{,}'
                r'\PY{+w}{ }\PY{l+m+mf}{2}\PY{+w}{ }\PY{p}{]}')
    assert output.count(expected) == batches


def test_F_opt():
    filename = TESTFILE
    o = check_success('-Fhighlight:tokentype=Name.Blubb,'
                      'names=TESTFILE filename', '-fhtml', filename)
    assert '<span class="n n-Blubb' in o


@pytest.mark.parametrize('flags', [(), ('-v',)])
@pytest.mark.parametrize(('filter_option', 'message'), [
    ('raiseonerror:excclass=bad', 'excclass option is not an exception class'),
    ('keywordcase:case=bad', 'Value for option case'),
])
def test_F_opt_invalid_options(flags, filter_option, message):
    error = check_failure(*flags, '-F', filter_option, TESTFILE)
    assert error.startswith('Error:')
    assert message in error


def test_H_opt():
    o = check_success('-H', 'formatter', 'html')
    assert 'HTML' in o
    o = check_success('-H', 'lexer', 'python')
    assert 'Python' in o
    o = check_success('-H', 'filter', 'raiseonerror')
    assert 'raiseonerror' in o
    e = check_failure('-H', 'lexer', 'foobar')
    assert 'not found' in e


def test_S_opt():
    o = check_success('-S', 'default', '-f', 'html', '-O', 'linenos=1')
    lines = o.splitlines()
    for line in lines[5:]:
        # every line is for a token class, except for the first 5 lines,
        # which define styles for `pre` and line numbers
        parts = line.split()
        assert parts[0].startswith('.')
        assert parts[1] == '{'
        if parts[0] != '.hll':
            assert parts[-4] == '}'
            assert parts[-3] == '/*'
            assert parts[-1] == '*/'
    check_failure('-S', 'default', '-f', 'foobar')
    # a plain error message, not the "unhandled exception" report
    assert check_failure(
        '-S', 'default', '-f', 'html', '-O', 'nowrap=maybe'
    ).startswith('Invalid value')


@pytest.mark.parametrize('class_name', ['', ':NamedFormatter'])
@pytest.mark.parametrize('extra_options', [[], ['-O', 'style=default', '-P', 'custom=a,b=c']])
def test_S_opt_external_formatter(tmp_path, class_name, extra_options):
    formatter_file = tmp_path / 'formatter.py'
    formatter_file.write_text(
        'from pygments.formatter import Formatter\n'
        'class CustomFormatter(Formatter):\n'
        '    def get_style_defs(self, arg):\n'
        '        return "|".join((self.style.name, arg, self.options.get("custom", "")))\n'
        'NamedFormatter = CustomFormatter\n'
    )
    output = check_success('-S', 'monokai', '-f', str(formatter_file) + class_name,
                           '-x', '-a', '.custom', *extra_options)
    # -S takes precedence over a style option, just as for built-in formatters.
    # splitlines(): the captured output has "\r\n" line endings on Windows
    assert output.splitlines() == [
        'monokai|.custom|' + ('a,b=c' if extra_options else '')]


def test_S_opt_external_formatter_requires_x(tmp_path):
    marker = tmp_path / 'executed'
    formatter_file = tmp_path / 'formatter.py'
    formatter_file.write_text(f'open({str(marker)!r}, "w").close()\n')
    error = check_failure('-S', 'default', '-f', str(formatter_file))
    assert 'no formatter found for name' in error
    assert not marker.exists()


@pytest.mark.parametrize('filename, message', [
    ('missing.py', 'cannot read'),
    ('empty.py', 'no valid CustomFormatter class found'),
    ('html_formatter.py:MissingFormatter', 'no valid MissingFormatter class found'),
])
def test_S_opt_external_formatter_errors(filename, message):
    error = check_failure('-S', 'default', '-f', path.join(TESTDIR, 'support', filename), '-x')
    assert message in error


@pytest.mark.parametrize('style_mode', [False, True])
@pytest.mark.parametrize('formatter_name, loader_args', [
    ('formatter.py', ('formatter.py',)),
    ('formatter.py:NamedFormatter', ('formatter.py', 'NamedFormatter')),
    (r'C:\formatters\formatter.py', (r'C:\formatters\formatter.py',)),
    (r'C:\formatters\formatter.py:NamedFormatter',
     (r'C:\formatters\formatter.py', 'NamedFormatter')),
])
def test_external_formatter_dispatch(monkeypatch, style_mode, formatter_name, loader_args):
    from pygments.formatters import HtmlFormatter

    calls = []

    def load_formatter(*args, **options):
        calls.append((args, options))
        return HtmlFormatter(**options)

    monkeypatch.setattr(cmdline, 'load_formatter_from_file', load_formatter)
    args = ['-S', 'monokai'] if style_mode else ['-l', 'python']
    output = check_success(*args, '-f', formatter_name, '-x', '-O', 'cssclass=custom', stdin=TESTCODE)
    assert output
    options = {'cssclass': 'custom'}
    if style_mode:
        options['style'] = 'monokai'
    assert calls == [(loader_args, options)]


CUSTOM_STYLE = '''
from pygments.style import Style
from pygments.token import Keyword
class CustomStyle(Style):
    styles = {Keyword: '#123456'}
class NamedStyle(Style):
    styles = {Keyword: '#abcdef'}
'''


@pytest.mark.parametrize('class_name, color', [('', '#123456'), (':NamedStyle', '#abcdef')])
def test_external_style(tmp_path, class_name, color):
    style_file = tmp_path / 'style.py'
    style_file.write_text(CUSTOM_STYLE)
    style = str(style_file) + class_name
    for args in [('-S', style, '-f', 'html'),
                 ('-O', 'full,style=' + style, '-f', 'html', '-l', 'python'),
                 ('-P', 'style=' + style, '-O', 'full', '-f', 'html', '-l', 'python')]:
        assert color in check_success('-x', *args, stdin=TESTCODE).lower()


CUSTOM_FILTER = '''
from pygments.filter import Filter, simplefilter
class CustomFilter(Filter):
    def filter(self, lexer, stream):
        for ttype, value in stream:
            yield ttype, value.replace('func', self.options.get('to', 'custom'))
@simplefilter
def named(self, lexer, stream, options):
    for ttype, value in stream:
        yield ttype, value.replace('func', options.get('to', 'named'))
'''


@pytest.mark.parametrize('suffix, result', [
    ('', 'custom'),
    (':to=a:b', 'a:b'),
    (':named', 'named'),
    (':named:to=a:b,x=1', 'a:b'),
])
def test_external_filter(tmp_path, suffix, result):
    filter_file = tmp_path / 'filter.py'
    filter_file.write_text(CUSTOM_FILTER)
    output = check_success('-x', '-F', str(filter_file) + suffix, '-F', 'keywordcase:case=upper',
                           '-l', 'python', '-f', 'null', stdin=TESTCODE)
    assert output.splitlines()[0] == f'DEF {result}(args):'


@pytest.mark.parametrize('filter_str, loader_args, options', [
    (r'C:\filter.py', (r'C:\filter.py', 'CustomFilter'), {}),
    (r'C:\filter.py:Named', (r'C:\filter.py', 'Named'), {}),
    (r'C:\filter.py:Named:a=b,c', (r'C:\filter.py', 'Named'), {'a': 'b', 'c': True}),
    (r'C:\filter.py:a=b', (r'C:\filter.py', 'CustomFilter'), {'a': 'b'}),
])
def test_external_filter_dispatch(monkeypatch, filter_str, loader_args, options):
    from pygments.filter import Filter

    calls = []

    def load_filter(*args, **options):
        calls.append((args, options))
        return Filter(**options)

    monkeypatch.setattr(cmdline, 'load_filter_from_file', load_filter)
    monkeypatch.setattr(Filter, 'filter', lambda self, lexer, stream: stream)
    check_success('-x', '-F', filter_str, '-l', 'python', stdin=TESTCODE)
    assert calls == [(loader_args, options)]


def test_external_filter_builtin_with_py_option():
    # ".py" in an option of a built-in filter is not a file to load
    check_success('-x', '-F', 'highlight:names=a.py', '-l', 'python', stdin=TESTCODE)


@pytest.mark.parametrize('args', [
    ('-S', '{}', '-f', 'html'),
    ('-O', 'style={}', '-f', 'html', '-l', 'python'),
    ('-F', '{}', '-l', 'python'),
])
def test_external_style_and_filter_errors(tmp_path, args):
    marker = tmp_path / 'executed'
    custom_file = tmp_path / 'custom.py'
    custom_file.write_text(f'open({str(marker)!r}, "w").close()\n')

    def check(*flags, name=custom_file):
        return check_failure(*flags, *(arg.format(name) for arg in args), stdin=TESTCODE)

    # without -x, the file is not executed
    check()
    assert not marker.exists()
    assert 'no valid Custom' in check('-x')
    assert marker.exists()
    assert 'no valid Missing class found' in check('-x', name=f'{custom_file}:Missing')
    assert 'cannot read' in check('-x', name=tmp_path / 'missing.py')
    custom_file.write_text('1/0\n')
    assert 'error when loading custom' in check('-x')


def test_N_opt():
    o = check_success('-N', 'test.py')
    assert 'python' == o.strip()
    o = check_success('-N', 'test.unknown')
    assert 'text' == o.strip()


def test_C_opt():
    o = check_success('-C', stdin='#!python3\n')
    assert 'python' == o.strip()
    o = check_success('-C', stdin='x')
    assert 'text' == o.strip()


def test_C_opt_with_explicit_guess_encoding():
    out = check_success('-C', '-O', 'inencoding=guess', stdin='#!python3\n')
    assert out.strip() == 'python'


@pytest.mark.parametrize('opts', [
    ('-X',),
    ('-L', '-lpy'),
    ('-L', '-fhtml'),
    ('-L', '-Ox'),
    ('-S', 'default', '-l', 'py', '-f', 'html'),
    ('-S', 'default'),
    ('-a', 'arg'),
    ('-H',),
    (TESTFILE, TESTFILE),
    ('-H', 'formatter'),
    ('-H', 'foo', 'bar'),
    ('-s',),
    ('-s', TESTFILE),
])
def test_invalid_opts(opts):
    check_failure(*opts, code=2)


def test_errors():
    # input file not found
    e = check_failure('-lpython', 'nonexistent.py')
    assert 'Error: cannot read infile' in e
    assert 'nonexistent.py' in e

    # lexer not found
    e = check_failure('-lfooo', TESTFILE)
    assert 'Error: no lexer for alias' in e

    # cannot load .py file without load_from_file flag
    e = check_failure('-l', 'nonexistent.py', TESTFILE)
    assert 'Error: no lexer for alias' in e

    # lexer file is missing/unreadable
    e = check_failure('-l', 'nonexistent.py', '-x', TESTFILE)
    assert 'Error: cannot read' in e

    # lexer file is malformed
    e = check_failure('-l', path.join(TESTDIR, 'support', 'empty.py'),
                      '-x', TESTFILE)
    assert 'Error: no valid CustomLexer class found' in e

    # formatter not found
    e = check_failure('-lpython', '-ffoo', TESTFILE)
    assert 'Error: no formatter found for name' in e

    # formatter for outfile not found
    e = check_failure('-ofoo.foo', TESTFILE)
    assert 'Error: no formatter found for file name' in e

    # cannot load .py file without load_from_file flag
    e = check_failure('-f', 'nonexistent.py', TESTFILE)
    assert 'Error: no formatter found for name' in e

    # formatter file is missing/unreadable
    e = check_failure('-f', 'nonexistent.py', '-x', TESTFILE)
    assert 'Error: cannot read' in e

    # formatter file is malformed
    e = check_failure('-f', path.join(TESTDIR, 'support', 'empty.py'),
                      '-x', TESTFILE)
    assert 'Error: no valid CustomFormatter class found' in e

    # output file not writable
    e = check_failure('-o', os.path.join('nonexistent', 'dir', 'out.html'),
                      '-lpython', TESTFILE)
    assert 'Error: cannot open outfile' in e
    assert 'out.html' in e

    # unknown filter
    e = check_failure('-F', 'foo', TESTFILE)
    assert 'Error: filter \'foo\' not found' in e


def test_exception():
    cmdline.highlight = None  # override callable to provoke TypeError
    try:
        # unexpected exception while highlighting
        e = check_failure('-lpython', TESTFILE)
        assert '*** Error while highlighting:' in e
        assert 'TypeError' in e

        # same with -v: should reraise the exception
        assert raises(Exception, check_failure, '-lpython', '-v', TESTFILE)
    finally:
        cmdline.highlight = highlight


def test_parse_opts():
    assert cmdline._parse_options(['  ', 'keyonly,key = value ']) == \
        {'keyonly': True, 'key': 'value'}
