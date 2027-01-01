"""Tests for the Less lexer."""

import pytest

from pygments.lexers.css import LessCssLexer
from pygments.token import Comment


@pytest.mark.parametrize('prefix', [
    '', '@media screen ', 'a { ', 'a { h2 ', 'a { .mixin ',
    '@color: red ', 'a { color: rgb(',
])
def test_less_final_line_comment(prefix):
    lexer = LessCssLexer(ensurenl=False)
    tokens = list(lexer.get_tokens(prefix + '// last'))
    assert tokens[-1] == (Comment.Single, '// last')
