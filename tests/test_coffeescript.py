"""
    CoffeeScript tests
    ~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import CoffeeScriptLexer
from pygments.token import Error, Keyword, Name, Number, Token

COFFEE_SLASH_GOLDEN = [
    # input_str, slashes_are_regex_here
    (r'/\\/', True),
    (r'/\\/i', True),
    (r'/\//', True),
    (r'/(\s)/', True),
    ('/a{2,8}/', True),
    ('/b*c?d+/', True),
    ('/(capture-match)/', True),
    ('/(?:do-not-capture-match)/', True),
    ('/this|or|that/', True),
    ('/[char-set]/', True),
    ('/[^neg-char_st]/', True),
    ('/^.*$/', True),
    (r'/\n(\f)\0\1\d\b\cm\u1234/', True),
    (r'/^.?([^/\\\n\w]*)a\1+$/.something(or_other) # something more complex', True),
    ("foo = (str) ->\n  /'|\"/.test str", True),
    ('a = a / b / c', False),
    ('a = a/b/c', False),
    ('a = a/b/ c', False),
    ('a = a /b/c', False),
    ('a = 1 + /d/.test(a)', True),
]


@pytest.fixture(scope='module')
def lexer():
    yield CoffeeScriptLexer()


@pytest.mark.parametrize('golden', COFFEE_SLASH_GOLDEN)
def test_coffee_slashes(lexer, golden):
    input_str, slashes_are_regex_here = golden
    output = list(lexer.get_tokens(input_str))
    print(output)
    for t, s in output:
        if '/' in s:
            is_regex = t is Token.String.Regex
            assert is_regex == slashes_are_regex_here, (t, s)


@pytest.mark.parametrize('identifier', [
    'éclair', '变量', 'π', 'имя', 'café', 'e\u0301', '𐐀name',
    'if\u0301', 'yes\u0301', 'Math\u0301', 'and\u0301', 'isnt\u0301',
])
@pytest.mark.parametrize('template, token', [
    ('{} = 1\n', Name.Variable),
    ('@{} = 1\n', Name.Variable.Instance),
    ('console.log {}\n', Name.Other),
    ('f = -> {}\n', Name.Other),
    ('obj.{} = 1\n', Name.Variable),
])
def test_unicode_identifiers(identifier, template, token):
    text = template.format(identifier)
    tokens = list(CoffeeScriptLexer().get_tokens_unprocessed(text))
    expected = ('@' if template.startswith('@') else
                'obj.' if template.startswith('obj.') else '') + identifier
    assert any(ttype is token and value == expected for _, ttype, value in tokens)
    assert not any(ttype is Error for _, ttype, _ in tokens)
    assert ''.join(value for _, _, value in tokens) == text


@pytest.mark.parametrize('text, token, expected', [
    ('if ready\n', Keyword, 'if'),
    ('yes\n', Keyword.Constant, 'yes'),
    ('Math.sqrt 4\n', Name.Builtin, 'Math'),
    ('123\n', Number.Integer, '123'),
    ('1.25\n', Number.Float, '1.25'),
    ('name = 1\n', Name.Variable, 'name'),
    ('@name = 1\n', Name.Variable.Instance, '@name'),
    ('name\n', Name.Other, 'name'),
    ('_name\n', Name.Other, '_name'),
    ('$name\n', Name.Other, '$name'),
])
def test_identifier_controls(text, token, expected):
    tokens = list(CoffeeScriptLexer().get_tokens_unprocessed(text))
    assert any(ttype is token and value == expected for _, ttype, value in tokens)
    assert ''.join(value for _, _, value in tokens) == text
