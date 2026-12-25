"""
    Pygments first-character dispatch tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import importlib.util
from pathlib import Path
import re
from unittest import mock

import pytest

from pygments._firstchar import (
    NON_ASCII, _build, _decode_firsts, _load_data, _pattern_firsts,
    analyse_pattern, encode_firsts, pattern_key, state_dispatch)
from pygments.lexer import RegexLexer, inherit
from pygments.lexers import CLexer, PythonLexer
from pygments.token import Error, Name, Number, Text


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
    # a lookbehind or a negative lookahead does not tell
    (r'(?<!x)a', {'a'}),
    (r'(?!b)a', {'a'}),
    # a lookahead does, if it cannot match the empty string
    (r'(?=\[\[)', {'['}),
    (r'(?=[ab])\w+', {'a', 'b'}),
    (r'x?(?=a)', {'x', 'a'}),
])
def test_known_first_characters(pattern, expected):
    assert firsts(pattern) == expected


@pytest.mark.parametrize('pattern', [
    r'',               # matches the empty string
    r'a*',             # nullable
    r'(?:abc)?',       # nullable
    r'\W+',            # negated category
    r'[^"]',           # negated set
    r'[^\S\n]+',       # negated category in a set
    r'.',              # any character
    r'(?=a*)',         # lookahead that can be empty
    r'(?i:a)b',        # inline flags
    r'(a?)\1b',        # group reference after a nullable group
    r'[\u0100-\u1fff]',  # large range
])
def test_unknown_first_characters(pattern):
    assert firsts(pattern) is None


@pytest.mark.parametrize('flags', [0, re.ASCII])
@pytest.mark.parametrize('category', [r'\d', r'\s', r'\w'])
def test_first_characters_of_a_category(category, flags):
    chars = firsts(category + 'z', flags)
    ascii = {chr(i) for i in range(128)
             if re.match(category, chr(i), flags)}
    assert chars - {NON_ASCII} == ascii
    # without re.ASCII, they match characters that are not ASCII as well
    assert (NON_ASCII in chars) == (not flags)
    assert firsts('[' + category + '_]z', flags) == chars | {'_'}


def test_large_sets_keep_only_their_ascii_characters():
    # 26 letters and 513 more characters, as in the letters of an identifier
    assert firsts(r'[a-z\u0100-\u0300]x') == set('abcdefghijklmnopqrstuvwxyz') | {NON_ASCII}
    # a set that is not large keeps its non-ASCII characters
    assert firsts(r'[a-z\u0100-\u0110]x') == set('abcdefghijklmnopqrstuvwxyz') | set(map(chr, range(0x100, 0x111)))
    # without ASCII characters, it still cannot start with one
    assert firsts(r'[\u0100-\u0300\u0400-\u0600]') == {NON_ASCII}


def test_ignorecase():
    assert firsts(r'abc', re.IGNORECASE) == {'a', 'A'}
    assert firsts(r'[a-c]x1', re.IGNORECASE) == set('abcABC')
    assert firsts(r'(?:<|\[)tag', re.IGNORECASE) == {'<', '['}
    assert firsts(r'(?i)<tag', 0) == {'<'}
    # re folds characters beyond str.lower(), e.g. "ſ" matches "s", so a
    # character that is not ASCII can start the pattern
    assert re.match(r'sa', '\u017fa', re.IGNORECASE)
    assert firsts(r'sa', re.IGNORECASE) == {'s', 'S', NON_ASCII}
    assert firsts(r'sa', re.IGNORECASE | re.ASCII) == {'s', 'S'}
    # how it folds characters that are not ASCII is not known
    assert firsts('\xe9a', re.IGNORECASE) is None
    assert firsts('[a-z\xe9]a', re.IGNORECASE) is None


_CASED = [char for char in map(chr, range(0x80, 0x110000))
          if char.lower() != char or char.upper() != char
          or char.casefold() != char]


@pytest.mark.parametrize('flags', [re.IGNORECASE,
                                   re.IGNORECASE | re.ASCII])
def test_ignorecase_has_all_the_characters_that_re_matches(flags):
    for code in range(128):
        char = chr(code)
        chars = firsts(re.escape(char) + 'z', flags)
        probe = re.compile(re.escape(char), flags)
        for other in map(chr, range(128)):
            assert (other in chars) == bool(probe.match(other))
        for other in _CASED:
            if probe.match(other):
                assert NON_ASCII in chars, (char, other)


def test_buckets_keep_rule_order():
    rules = [(re.compile(p).match, t, None) for p, t in (
        (r'[^ab]\d*', Number),
        (r'a+', Name),
        (r'[ab]c', Name),
        (r'\S+', Text),
    )]
    buckets, broad = _build(rules)
    assert broad == [rules[0], rules[3]]
    assert buckets['a'] == [rules[0], rules[1], rules[2], rules[3]]
    assert buckets['b'] == [rules[0], rules[2], rules[3]]


def test_rules_for_any_non_ascii_character():
    letters = r'[a-z\u0100-\u0300]+'  # a large set: ASCII letters, NON_ASCII
    rules = [(re.compile(p).match, t, None) for p, t in (
        (r'[0-9]+', Number),
        (letters, Name),
        (r'[\u03b1-\u03c9]', Text),  # a small set of non-ASCII characters
        (r'#', Text),
    )]
    buckets, default = _build(rules)
    # the rule for the large set is not tried for the other ASCII characters
    assert buckets['a'] == [rules[1]]
    assert buckets['#'] == [rules[3]]
    assert buckets[' '] == []
    # but it is for a non-ASCII character, in the order of the rules
    assert default == [rules[1]]
    assert buckets['\u03b1'] == [rules[1], rules[2]]
    assert buckets.get('\u4e2d', default) == [rules[1]]


def test_non_ascii_text_with_a_large_set():
    class Lexer(RegexLexer):
        tokens = {'root': [
            (r'[a-z\u0100-\u0300]+', Name),
            (r'[0-9]+', Number),
            (r'\s+', Text),
        ]}

    text = 'abc \u0101\u0102 123 \u0300x \u4e2d'
    tokens = list(Lexer().get_tokens_unprocessed(text))
    assert [(t, v) for _, t, v in tokens] == [
        (Name, 'abc'), (Text, ' '), (Name, '\u0101\u0102'), (Text, ' '),
        (Number, '123'), (Text, ' '), (Name, '\u0300x'), (Text, ' '),
        (Error, '\u4e2d')]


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


@pytest.mark.parametrize('chars', [
    {'a'}, set('abc'), set('azAZ_'), {'\t', ' ', '\n'}, {'\u00e4', '\U0001f600'},
    {'\ud800', '\udfff'}, set(map(chr, range(0x20, 0x7f))),
])
def test_encoded_first_characters(chars):
    encoded = encode_firsts(chars)
    assert len(encoded) % 2 == 0
    assert _decode_firsts(encoded) == chars
    assert encode_firsts(None) is None


def test_encoded_first_characters_are_ranges():
    assert encode_firsts(set('abcdXYZ_')) == 'XZ__ad'


def test_pattern_key():
    key = pattern_key('a+', re.MULTILINE)
    assert key == pattern_key('a+', re.MULTILINE)
    assert len(key) == 16
    assert key != pattern_key('a+', 0)
    assert key != pattern_key('a*', re.MULTILINE)
    # lone surrogates in a pattern
    assert pattern_key('[\ud800-\udfff]', 0)


def test_prebuilt_first_characters_are_used():
    # The tables of a built-in lexer must not need to parse a pattern.
    for cls in (PythonLexer, CLexer):
        tokendefs = cls()._tokens
        with mock.patch('pygments._firstchar.analyse_pattern',
                        side_effect=AssertionError('pattern was analysed')):
            for state in tokendefs:
                state_dispatch(tokendefs)[state]
        assert any(buckets for buckets, _ in tokendefs.dispatch.values())


def test_prebuilt_first_characters_give_the_same_tables():
    tokendefs = PythonLexer()._tokens
    for state, rules in tokendefs.items():
        with_data = _build(rules, _load_data(PythonLexer.__module__))
        without_data = _build(rules)
        assert with_data == without_data


def test_patterns_without_prebuilt_data_are_analysed():
    class Lexer(RegexLexer):
        tokens = {'root': [(r'a', Name), (r'[0-9]', Number)]}

    assert Lexer.__module__ == __name__
    assert _load_data(__name__) == {}
    with mock.patch('pygments._firstchar.analyse_pattern',
                    wraps=analyse_pattern) as analyse:
        buckets, _ = state_dispatch(Lexer()._tokens)['root']
    assert analyse.call_count == 2
    assert set(buckets) == {'a'} | set('0123456789')


def test_prebuilt_first_characters_are_used_for_inherited_patterns():
    # Only the patterns that a lexer outside of Pygments adds to those of a
    # built-in one have to be analysed.
    class Lexer(PythonLexer):
        tokens = {'numbers': [(r'0x', Number), inherit]}

    assert Lexer.__module__ == __name__
    tokendefs = Lexer()._tokens
    with mock.patch('pygments._firstchar.analyse_pattern',
                    wraps=analyse_pattern) as analyse:
        for state in tokendefs:
            state_dispatch(tokendefs)[state]
    assert {call[0][0].pattern for call in analyse.call_args_list} == {'0x'}


def test_changed_pattern_does_not_use_prebuilt_data():
    compiled = re.compile('abc', re.MULTILINE)
    data = {pattern_key('abc', compiled.flags): 'zz'}
    assert _pattern_firsts(compiled.match, data) == {'z'}
    # the same text with other flags, or other text, has no entry
    assert _pattern_firsts(re.compile('abc').match, data) == {'a'}
    assert _pattern_firsts(re.compile('abd', re.MULTILINE).match, data) == {'a'}


def test_prebuilt_data_is_up_to_date():
    # The data depends on the patterns of the lexers and on how they are
    # analysed, so it has to be regenerated after a change to either.
    spec = importlib.util.spec_from_file_location(
        'gen_firstchars', Path(__file__).parent.parent / 'scripts' / 'gen_firstchars.py')
    gen = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(gen)
    expected = gen.generate()

    existing = {file.name: file.read_text(encoding='ascii')
                for file in gen.data_dir.glob('[!_]*.py')}
    assert sorted(existing) == sorted(expected), \
        'run "tox -e firstchars" to update the first characters of the lexers'
    outdated = [name for name in expected if existing[name] != expected[name]]
    assert not outdated, \
        f'run "tox -e firstchars" to update the first characters of {outdated}'
