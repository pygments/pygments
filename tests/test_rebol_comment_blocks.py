"""
    Pygments REBOL and Red comment block tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.rebol import RebolLexer, RedLexer
from pygments.token import Comment, Error, Name, Number


@pytest.mark.parametrize('lexer_cls', [RebolLexer, RedLexer])
@pytest.mark.parametrize('body', [
    'print (1 + 2)',
    '(1)',
    '((1 + 2) * 3)',
    '[print (1 + 2)]',
    '(reduce [1 (2 + 3)])',
    'print (1 + 2) print (3 + 4)',
    'print (\n1 + 2\n)',
    'print "(literal)"',
    'print {nested {(literal)}}',
    'print "]" (1)',
    'print {]} (1)',
    'print 1',
    '',
])
@pytest.mark.parametrize('ending', ['', '\n'])
def test_comment_block_parentheses(lexer_cls, body, ending):
    comment = f'comment [{body}]'
    source = f'{comment}\nprint 42{ending}'
    tokens = list(lexer_cls(stripnl=False, ensurenl=False).get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert not any(token is Error for _, token, _ in tokens)
    assert ''.join(value for _, token, value in tokens if token in Comment) == comment
    assert (len(comment) + 1, Name.Builtin, 'print') in tokens
    assert (len(comment) + 7, Number, '42') in tokens


@pytest.mark.parametrize('lexer_cls', [RebolLexer, RedLexer])
@pytest.mark.parametrize('source', [
    'comment [print (1 + 2)',
    'comment [[(1)]',
    'comment [(\n1 + 2\n)',
])
def test_unterminated_comment_blocks_keep_parentheses(lexer_cls, source):
    tokens = list(lexer_cls().get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert all(token in Comment for _, token, _ in tokens)


@pytest.mark.parametrize('lexer_cls', [RebolLexer, RedLexer])
def test_ordinary_parentheses_are_not_comments(lexer_cls):
    source = 'print (1 + 2)'
    tokens = list(lexer_cls().get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert not any(token in Comment or token is Error for _, token, _ in tokens)
