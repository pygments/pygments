"""Regression tests for Groovy slashy strings and division."""

import pytest

from pygments.lexers.jvm import GroovyLexer
from pygments.token import Number, Operator, String


@pytest.mark.parametrize('operand', [
    '30', '1.5', '0x20', '30L', 'num', 'this',
    'true', 'false', 'null', '(num)', 'values[0]', '{ 30 }',
    '"text"', "'text'", '"""text"""', "'''text'''", '/text/', '$/text/$',
    'num++', 'num--',
])
@pytest.mark.parametrize('gap', [' ', ' /* comment */ '])
def test_division_after_value(operand, gap):
    text = 'result = ' + operand + gap + '/ 2 / 3\n'
    tokens = list(GroovyLexer().get_tokens_unprocessed(text))
    start = text.index(gap + '/ 2') + len(gap)
    assert [(token, value) for offset, token, value in tokens
            if offset >= start and value.strip()] == [
        (Operator, '/'), (Number.Integer, '2'),
        (Operator, '/'), (Number.Integer, '3'),
    ]
    assert ''.join(value for _, _, value in tokens) == text


@pytest.mark.parametrize('prefix', [
    'def text = ', 'return ', 'assert ', 'values = [', 'call(',
    'text =~ ', 'text ==~ ', 'pattern = ~', 'text = yes ? ',
    'text = no ? other : ', 'text = ',
])
def test_slashy_string_at_expression_start(prefix):
    text = prefix + '/hello/\n'
    tokens = list(GroovyLexer().get_tokens_unprocessed(text))
    assert any(token is String and value == '/hello/' for _, token, value in tokens)
    assert ''.join(value for _, _, value in tokens) == text


def test_reported_division_between_slashy_strings():
    text = ('def str1 = /String one/\n'
            'int num = 30 / 3\n'
            'num /= 10\n'
            'def str2 = /String two/\n')
    tokens = list(GroovyLexer().get_tokens_unprocessed(text))
    assert [value for _, token, value in tokens if token is String] == [
        '/String one/', '/String two/',
    ]
    assert [value for _, token, value in tokens if token is Operator].count('/') == 2
    assert ''.join(value for _, _, value in tokens) == text


def test_newline_allows_slashy_string():
    text = 'value\n/hello/\n'
    assert (String, '/hello/') in list(GroovyLexer().get_tokens(text))


def test_line_comment_allows_next_line_slashy_string():
    text = 'value // comment\n/hello/\n'
    assert (String, '/hello/') in list(GroovyLexer().get_tokens(text))
