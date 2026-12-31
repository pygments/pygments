"""Tests for qualified type references in Java."""

import pytest

from pygments.lexers import AspectJLexer, JavaLexer
from pygments.token import Name, Punctuation


@pytest.mark.parametrize(('source', 'package', 'name'), [
    ('java.lang.String method() { return x; }', 'java.lang', 'String'),
    ('java.lang.String field;', 'java.lang', 'String'),
    ('void main(java.lang.String[] args) {}', 'java.lang', 'String'),
    ('java.lang.String local = field;', 'java.lang', 'String'),
    ('java.util.List<String> xs;', 'java.util', 'List'),
    ('java.util.List <String> xs;', 'java.util', 'List'),
    ('java.util.Map.Entry e;', 'java.util', 'Map'),
    ('java.util.Map<String, Integer> m;', 'java.util', 'Map'),
    ('new java.util.ArrayList<>();', 'java.util', 'ArrayList'),
    ('new java.lang.String[2][];', 'java.lang', 'String'),
    ('void run() throws java.io.IOException {}', 'java.io', 'IOException'),
    ('void run() throws E, java.io.IOException {}', 'java.io', 'IOException'),
    ('(java.lang.String) o', 'java.lang', 'String'),
    ('(java.lang.String[][]) o', 'java.lang', 'String'),
    ('o instanceof java.lang.String s', 'java.lang', 'String'),
    ('if (o instanceof java.lang.String) {}', 'java.lang', 'String'),
    ('for (java.lang.String s : list) {}', 'java.lang', 'String'),
])
def test_qualified_type(source, package, name):
    tokens = list(JavaLexer().get_tokens(source))
    start = tokens.index((Name.Namespace.Ref, package))
    assert tokens[start:start + 3] == [
        (Name.Namespace.Ref, package),
        (Punctuation, '.'),
        (Name.Class.Ref, name),
    ]


@pytest.mark.parametrize('lexer', [JavaLexer, AspectJLexer])
def test_qualified_return_type(lexer):
    source = '@Override public java.lang.String method() { return obj.method(); }'
    tokens = list(lexer().get_tokens(source))
    assert (Name.Decorator, '@Override') in tokens
    assert (Name.Namespace.Ref, 'java.lang') in tokens
    assert (Name.Class.Ref, 'String') in tokens
    assert (Name.Function, 'method') in tokens
    assert (Name.Function.Call, 'method') in tokens


def test_nested_types():
    source = 'java.util.Map.Entry<String, List<java.lang.Integer[]>>[] entries;'
    tokens = list(JavaLexer().get_tokens(source))
    assert tokens[:5] == [
        (Name.Namespace.Ref, 'java.util'),
        (Punctuation, '.'),
        (Name.Class.Ref, 'Map'),
        (Punctuation, '.'),
        (Name.Class.Ref, 'Entry'),
    ]
    assert (Name.Namespace.Ref, 'java.lang') in tokens
    assert (Name.Class.Ref, 'Integer') in tokens


def test_member_access():
    source = ('obj.field + obj.method(); f(obj.VALUE, obj.Factory()); '
              'if (obj.FLAG) return obj.VALUE<limit; java.lang.System.out.println(x);')
    tokens = list(JavaLexer().get_tokens(source))
    assert (Name.Attribute, 'field') in tokens
    assert (Name.Function.Call, 'method') in tokens
    assert (Name.Attribute, 'FLAG') in tokens
    assert tokens.count((Name.Attribute, 'VALUE')) == 2
    assert (Name.Function.Call, 'Factory') in tokens
    assert (Name.Attribute, 'out') in tokens
    assert not any(t in (Name.Namespace.Ref, Name.Class.Ref) for t, _ in tokens)
