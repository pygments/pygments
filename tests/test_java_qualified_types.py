"""Tests for qualified type names in Java declarations."""

import pytest

from pygments.lexers import JavaLexer
from pygments.token import Name, Punctuation


@pytest.mark.parametrize('source', [
    'java.lang.String field;',
    'void main(java.lang.String[] args) {}',
    'java.lang.String local = field;',
])
def test_qualified_type(source):
    tokens = list(JavaLexer().get_tokens(source))
    start = tokens.index((Name.Namespace.Ref, 'java.lang'))
    assert tokens[start:start + 3] == [
        (Name.Namespace.Ref, 'java.lang'),
        (Punctuation, '.'),
        (Name.Class.Ref, 'String'),
    ]


def test_member_access():
    tokens = list(JavaLexer().get_tokens('obj.field + obj.method();'))
    assert (Name.Attribute, 'field') in tokens
    assert (Name.Function.Call, 'method') in tokens
