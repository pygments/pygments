"""Regression coverage for nested Kotlin function type parameters."""

import pytest

from pygments.lexers import KotlinLexer
from pygments.token import Error, Name, Operator


@pytest.mark.parametrize('bound', [
    'Comparable<T>',
    'Map<String, T>',
    'Map<String, List<T>>',
    'Map<String, Map<Int, List<T>>>',
    'Comparable < T >',
    'Map<\nString,\nList<T>\n>',
])
@pytest.mark.parametrize('parameters', ['T : {bound}', 'R, T : {bound}'])
@pytest.mark.parametrize('name', ['example', 'T.example'])
def test_nested_generic_function_bounds(bound, parameters, name):
    source = f'fun <{parameters.format(bound=bound)}> {name}(value: T): T = value\n'
    tokens = list(KotlinLexer().get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert not any(ttype in Error for _, ttype, _ in tokens)
    assert [value for _, ttype, value in tokens if ttype is Name.Function] == ['example']
    assert [value for _, ttype, value in tokens if ttype is Operator] == [
        char for char in source if char in '<>='
    ]


@pytest.mark.parametrize('source', [
    'fun <T> example(value: T): T = value\n',
    'fun <T, R> example(value: T): R = convert(value)\n',
    'fun <T : Number> example(value: T): T = value\n',
    'fun <reified T> example(value: T): T = value\n',
    'fun example(value: Int): Boolean = value < 2 && value > 0\n',
    'val text = "<T : Comparable<T>>"\n',
    '// <T : Comparable<T>>\nfun example() = 1\n',
])
def test_generic_controls(source):
    tokens = list(KotlinLexer().get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert not any(ttype in Error for _, ttype, _ in tokens)
