"""
    Pygments first-character dispatch tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re

import pytest

from pygments._firstchar import _build, _pattern_firsts, state_dispatch
from pygments.lexer import RegexLexer
from pygments.token import Name, Number, Text


def firsts(pattern, flags=re.MULTILINE):
    return _pattern_firsts(re.compile(pattern, flags).match)


@pytest.mark.parametrize('pattern, expected', [
    (r'abc', {'a'}),
    (r'[a-c]x', set('abc')),
    (r'(?:foo|bar)\b', {'f', 'b'}),
    (r'(a|b)?c', {'a', 'b', 'c'}),
    (r'a*b', {'a', 'b'}),
    (r'^#', {'#'}),
    (r'\b(?:if|else)\b', {'i', 'e'}),
])
def test_known_first_characters(pattern, expected):
    assert firsts(pattern) == expected


@pytest.mark.parametrize('pattern', [
    r'',               # matches the empty string
    r'a*',             # nullable
    r'(?:abc)?',       # nullable
    r'\w+',            # category
    r'[^"]',           # negated set
    r'.',              # any character
    r'(?<!x)a',        # lookbehind
    r'(?=a)a',         # lookahead
    r'(?i:a)b',        # inline flags
    r'(a?)\1b',        # group reference after a nullable group
    r'[\u0100-\u1fff]',  # large range
])
def test_unknown_first_characters(pattern):
    assert firsts(pattern) is None


def test_ignorecase_is_not_bucketed():
    # re folds characters beyond str.lower(), e.g. "ſ" matches "s"
    assert firsts(r'sa', re.IGNORECASE) is None
    assert re.match(r'sa', '\u017fa', re.IGNORECASE)


def test_buckets_keep_rule_order():
    rules = [(re.compile(p).match, t, None) for p, t in (
        (r'\d+', Number),
        (r'a+', Name),
        (r'[ab]c', Name),
        (r'\s+', Text),
    )]
    buckets, broad = _build(rules)
    assert broad == [rules[0], rules[3]]
    assert buckets['a'] == [rules[0], rules[1], rules[2], rules[3]]
    assert buckets['b'] == [rules[0], rules[2], rules[3]]


def test_equal_buckets_are_shared():
    rules = [(re.compile(p).match, Name, None) for p in (r'[a-c]x', r'q')]
    buckets, _ = _build(rules)
    assert buckets['a'] is buckets['b'] is buckets['c']


def test_dispatch_is_built_on_first_use():
    class Lexer(RegexLexer):
        tokens = {
            'root': [(r'a', Name, 'other'), (r'b', Text)],
            'other': [(r'\d', Number, '#pop')],
        }

    list(Lexer().get_tokens('b'))
    assert set(Lexer._tokens.dispatch) == {'root'}
    list(Lexer().get_tokens('a1'))
    assert set(Lexer._tokens.dispatch) == {'root', 'other'}
    assert state_dispatch(Lexer._tokens) is Lexer._tokens.dispatch
    with pytest.raises(KeyError):
        Lexer._tokens.dispatch['missing']
