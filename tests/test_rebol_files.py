"""
    Pygments REBOL and Red lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.rebol import RebolLexer, RedLexer
from pygments.token import Error, Name, String


@pytest.mark.parametrize('lexer_cls', [RebolLexer, RedLexer])
@pytest.mark.parametrize('path', [
    'folder(with)/file.txt', '(file).txt', 'left(right', 'left)right',
    '((nested))/file', 'space (one)/file (two).txt', '|(a)|', '',
    'plain-file.txt', 'a_b-c.2',
])
@pytest.mark.parametrize('ending', ['', '\n'])
def test_quoted_file_characters(lexer_cls, path, ending):
    literal = f'%"{path}"'
    source = f'{literal} print 1{ending}'
    tokens = list(lexer_cls(stripnl=False, ensurenl=False).get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert not any(token is Error for token, _ in tokens)
    assert ''.join(value for token, value in tokens if token is Name.Decorator) == literal
    assert (Name.Builtin, 'print') in tokens


@pytest.mark.parametrize('lexer_cls', [RebolLexer, RedLexer])
@pytest.mark.parametrize('escape', ['^^', '^"', '^(28)', '^(29)', '^/'])
def test_quoted_file_keeps_caret_escapes(lexer_cls, escape):
    literal = f'%"left({escape})right"'
    source = f'{literal} print 1'
    tokens = list(lexer_cls(stripnl=False, ensurenl=False).get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert ''.join(value for token, value in tokens if token is Name.Decorator) == literal
    assert (Name.Builtin, 'print') in tokens


@pytest.mark.parametrize('lexer_cls', [RebolLexer, RedLexer])
@pytest.mark.parametrize('literal', ['"left(right)"', '{left(right)}'])
def test_parentheses_in_regular_strings(lexer_cls, literal):
    tokens = list(lexer_cls(ensurenl=False).get_tokens(literal))
    assert ''.join(value for _, value in tokens) == literal
    assert all(token is String for token, _ in tokens)
