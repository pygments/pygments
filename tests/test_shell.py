"""
    Pygments shell lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.shell import BashLexer, BashSessionLexer
from pygments.token import Generic, Name, String, Text


def test_heredoc_on_the_last_line_without_a_newline():
    # The end of the text ends the line, as the newline that `ensurenl` adds
    # does, so that the here-document has an empty body, and a long line of
    # `<<` is not scanned to its end for each of them.
    text = 'cat <<EOF a <<EOF b'
    without = list(BashLexer(ensurenl=False).get_tokens(text))
    with_newline = list(BashLexer().get_tokens(text))
    assert with_newline[-1] == (String, '\n')
    assert without == with_newline[:-1]
    assert (String.Delimiter, 'EOF') in without


@pytest.mark.parametrize('ending', ['', '\n'])
def test_session_final_output(ending):
    text = '$ ls\nfile.txt' + ending
    tokens = list(BashSessionLexer().get_tokens_unprocessed(text))
    assert tokens[-1] == (5, Generic.Output, 'file.txt' + ending)


def test_bash_builtin_arguments():
    tokens = BashLexer().get_tokens('python setup.py test\nprintf echo\njobs jobs jobs')
    assert [(token, value) for token, value in tokens if token in (Text, Name.Builtin)] == [
        (Text, 'python'), (Text, 'setup.py'), (Text, 'test'),
        (Name.Builtin, 'printf'), (Text, 'echo'),
        (Name.Builtin, 'jobs'), (Text, 'jobs'), (Text, 'jobs'),
    ]


@pytest.mark.parametrize(('source', 'builtins'), [
    ('<in echo test; >out echo test; 2> errors echo test', ['echo', 'echo', 'echo']),
    ('if ! test -e foo; then exec echo test; fi', ['test', 'exec', 'echo']),
    ('A=foo B=bar test -f foo | echo test && printf echo', ['test', 'echo', 'printf']),
    ('echo "$(printf echo)" test', ['echo', 'printf']),
    ('echo `printf echo` test', ['echo', 'printf']),
    ('A=$(printf echo) test -f foo', ['printf', 'test']),
])
def test_bash_builtin_commands(source, builtins):
    tokens = BashLexer().get_tokens(source)
    assert [value for token, value in tokens if token is Name.Builtin] == builtins
