"""Regression tests for BibTeX field-only documentation snippets."""

import pytest

from pygments.lexer import LexerContext
from pygments.lexers.bibtex import BibTeXLexer
from pygments.token import Comment, Error, Name, Number, Punctuation, String


def tokens(source, **options):
    return list(BibTeXLexer(**options).get_tokens_unprocessed(source))


@pytest.mark.parametrize('source, expected', [
    ('author = {Braun, Jan},', [(Name.Attribute, 'author'), (String, 'Braun, Jan')]),
    ('title = "A title",', [(Name.Attribute, 'title'), (String, 'A title')]),
    ('year = 2009', [(Name.Attribute, 'year'), (Number, '2009')]),
    ('month = jan # "--" # feb,', [(Name.Variable, 'jan'), (Name.Variable, 'feb')]),
    ('title = {A {nested} title},', [(String, 'nested')]),
    ('title = "A {nested} title",', [(String, 'nested')]),
    ('AUTHOR={One},\nyear=2026,', [(Name.Attribute, 'AUTHOR'), (Name.Attribute, 'year')]),
    ('\n  author\t=\n{A, B},\n', [(Name.Attribute, 'author'), (String, 'A, B')]),
    ('author={A},title={B}', [(Name.Attribute, 'author'), (Name.Attribute, 'title')]),
    ('title={a@b.com # not a macro, = value}', [(String, 'a@b.com # not a macro, = value')]),
])
def test_field_fragments(source, expected):
    result = tokens(source, startinline=True)
    assert not any(token in Error or token in Comment for _, token, _ in result)
    assert ''.join(value for _, _, value in result) == source
    offset = 0
    for index, _, value in result:
        assert index == offset
        offset += len(value)
    for pair in expected:
        assert pair in [(token, value) for _, token, value in result]


@pytest.mark.parametrize('value', [True, 'true', 'yes', '1', 1])
def test_startinline_true_values(value):
    assert (0, Name.Attribute, 'author') in tokens('author={A}', startinline=value)


@pytest.mark.parametrize('value', [False, 'false', 'no', '0', 0])
def test_startinline_false_values(value):
    source = 'author={A}'
    assert tokens(source, startinline=value) == [(0, Comment, source)]


@pytest.mark.parametrize('source', [
    '', ' ', 'author = {Braun, Jan},',
    '@article{entry, author={A},year=2026}',
    '@article(entry, author={A},year=2026)',
    '@string{abbr={A}}\n@preamble{"prefix"}\n',
    'ordinary text\n@comment{Some ignored text}\n',
])
def test_default_is_not_field_mode(source):
    assert tokens(source) == tokens(source, startinline=False)


def test_default_field_fragment_is_a_comment():
    source = 'author = {Braun, Jan},'
    assert tokens(source) == [(0, Comment, source)]


def test_explicit_context_takes_priority():
    source = 'author = {Braun, Jan},'
    ctx = LexerContext(source, 0)
    assert list(BibTeXLexer(startinline=True).get_tokens_unprocessed(context=ctx)) == [
        (0, Comment, source),
    ]


def test_reuse_does_not_keep_fragment_state():
    lexer = BibTeXLexer(startinline=True)
    # An incomplete string must not leak state into the next call.
    list(lexer.get_tokens_unprocessed('title = {unfinished'))
    assert list(lexer.get_tokens_unprocessed('year=2026')) == [
        (0, Name.Attribute, 'year'), (4, Punctuation, '='), (5, Number, '2026'),
    ]


@pytest.mark.parametrize('source', [
    'author={Braun, Jan},', 'title="quoted",', 'title={outer {inner}},',
    'month=jan # "--" # feb,', 'year=2026', 'title={},', 'title="",',
    'author={A},year=2026,', 'title={line one\nline two},\nyear=2026,',
    'title="line one\nline two",', 'author={A},\r\nyear=2026,',
    '  author\t=\n{A},\n', 'title={A, # @ = B},',
])
def test_fields_match_the_same_fields_inside_an_entry(source):
    prefix = '@article{key,'
    wrapped = tokens(prefix + source + '}')
    expected = [(index - len(prefix), token, value)
                for index, token, value in wrapped
                if len(prefix) <= index < len(prefix) + len(source)]
    assert tokens(source, startinline=True) == expected


def test_public_lexer_api():
    from pygments.lexers import get_lexer_by_name

    result = list(get_lexer_by_name('bibtex', startinline=True).get_tokens('year=2026'))
    assert (Name.Attribute, 'year') in result
    assert (Number, '2026') in result
