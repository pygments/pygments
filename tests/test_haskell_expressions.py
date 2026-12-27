"""Tests for Haskell identifiers at the start of an expression."""

import pytest

from pygments.lexers import HaskellLexer
from pygments.token import Name


@pytest.mark.parametrize('source', ['n', 'n*2', '2*n', 'n + 1', 'n * 123', 'n / 1.5', 'number'])
def test_expression_identifier(source):
    names = [(token, text) for token, text in HaskellLexer().get_tokens(source)
             if token in Name]
    assert names == [(Name, 'number' if source == 'number' else 'n')]


@pytest.mark.parametrize('source', ['n = 1', 'n :: Int', 'n x = x', 'n >< m = n', 'n\n  | True = 1'])
def test_binding_identifier(source):
    assert next(HaskellLexer().get_tokens(source)) == (Name.Function, 'n')
