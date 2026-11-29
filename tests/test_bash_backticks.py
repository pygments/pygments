"""
    Pygments Bash lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.shell import BashLexer, SlurmBashLexer
from pygments.token import Comment, String, Text, Whitespace


@pytest.mark.parametrize('lexer_cls', [BashLexer, SlurmBashLexer])
@pytest.mark.parametrize('comment', [
    '#', '# note', '# single quote \'', '# double quote "',
    '# dollar $value', '# paren )', '# open $((',
    '# paired slashes \\\\', '# escaped \\` backtick',
    '# escaped \\\\\\` backtick',
])
@pytest.mark.parametrize('ending', ['\n', ''])
def test_backtick_comment_stops_before_closing_delimiter(lexer_cls, comment, ending):
    source = f'echo left `{comment}` right{ending}'
    tokens = list(lexer_cls(stripnl=False, ensurenl=False).get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert [value for token, value in tokens if token is Comment.Single] == [comment]
    assert [value for token, value in tokens if token is String.Backtick] == ['`', '`']
    assert (Text, 'right') in tokens
    assert tokens[-1] == ((Whitespace, '\n') if ending else (Text, 'right'))


@pytest.mark.parametrize('comment', [
    '# note\n', '# escaped \\` backtick\n', '# trailing \\\n',
])
def test_backtick_comment_ends_at_newline(comment):
    source = f'echo left `{comment}printf middle` right\n'
    tokens = list(BashLexer().get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert [value for token, value in tokens if token is Comment.Single] == [comment]
    assert (Text, 'middle') in tokens
    assert (Text, 'right') in tokens


@pytest.mark.parametrize('source, comment', [
    ('# outside ` still comment\n', '# outside ` still comment\n'),
    ('echo left # outside ` still comment\n', '# outside ` still comment\n'),
    ('echo $(# close ) still comment\nprintf middle)\n', '# close ) still comment\n'),
])
def test_other_comment_boundaries_are_preserved(source, comment):
    tokens = list(BashLexer(stripnl=False, ensurenl=False).get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert [value for token, value in tokens if token is Comment.Single] == [comment]


@pytest.mark.parametrize('source', [
    'echo `printf middle` right\n',
    'echo "`#`" right\n',
    'echo "literal # text" right\n',
    "echo 'literal # text' right\n",
    'echo word#suffix right\n',
    'echo `printf word#suffix` right\n',
    'echo `printf \\#` right\n',
])
def test_hashes_outside_comments_are_preserved(source):
    tokens = list(BashLexer().get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert not any(token in Comment for token, _ in tokens)
    assert (Text, 'right') in tokens
