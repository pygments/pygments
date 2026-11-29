"""
    Pygments literate Haskell tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.haskell import (
    LiterateAgdaLexer, LiterateCryptolLexer, LiterateHaskellLexer,
    LiterateIdrisLexer,
)
from pygments.token import Comment, Keyword, Number, Text


@pytest.mark.parametrize('options', [{}, {'litstyle': 'bird'}])
@pytest.mark.parametrize('padding', ['', ' ', '\t', ' \t'])
def test_inverted_matches_executable(options, padding):
    ordinary = f'>{padding}main = 42\n'
    inverted = f'<{padding}main = 42\n'
    normal = list(LiterateHaskellLexer(**options).get_tokens_unprocessed(ordinary))
    spec = list(LiterateHaskellLexer(**options).get_tokens_unprocessed(inverted))
    assert spec[0] == (0, Comment.Special, '<' + padding)
    assert spec[1:] == normal[1:]
    assert any(token is Number.Integer and value == '42' for _, token, value in spec)


def test_mixed_prose_and_bird_code():
    source = 'Prose\n\n> actual = 1\n\n< example = 2\n\nMore prose\n'
    tokens = list(LiterateHaskellLexer().get_tokens_unprocessed(source))
    assert [value for _, token, value in tokens if token is Comment.Special] == ['> ', '< ']
    assert [value for _, token, value in tokens if token is Number.Integer] == ['1', '2']
    assert any(token is Text and 'More prose' in value for _, token, value in tokens)


def test_multiline_specification():
    source = '< {- a comment\n<    continued -}\n< example = let x = 1\n<           in x + 2\n'
    tokens = list(LiterateHaskellLexer().get_tokens_unprocessed(source))
    assert [value[0] for _, token, value in tokens if token is Comment.Special] == ['<'] * 4
    assert any(token in Comment and 'continued' in value for _, token, value in tokens)
    assert [value for _, token, value in tokens if token is Keyword.Reserved] == ['let', 'in']


@pytest.mark.parametrize('options', [{}, {'litstyle': 'bird'}, {'litstyle': 'latex'}])
@pytest.mark.parametrize('source', [
    '< f = 1\n',
    'prose\n< f = 1\n> g = 2\nmore prose\n',
    '<\n<\t\n< f = 1\n',
    '',
])
def test_roundtrip_and_offsets(options, source):
    tokens = list(LiterateHaskellLexer(**options).get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert all(source[index:index + len(value)] == value for index, _, value in tokens)


@pytest.mark.parametrize('cls,options', [
    (LiterateIdrisLexer, {}),
    (LiterateCryptolLexer, {}),
    (LiterateAgdaLexer, {}),
])
def test_other_literate_languages_not_opted_in(cls, options):
    source = '< value = 42\n'
    tokens = list(cls(**options).get_tokens_unprocessed(source))
    assert not any(token is Comment.Special and value.startswith('<') for _, token, value in tokens)
    assert not any(token is Number.Integer and value == '42' for _, token, value in tokens)


def test_latex_mode_not_opted_in():
    source = '\\documentclass{article}\n< example = 42\n\\begin{code}\nactual = 1\n\\end{code}\n'
    tokens = list(LiterateHaskellLexer().get_tokens_unprocessed(source))
    assert not any(token is Comment.Special and value.startswith('<') for _, token, value in tokens)
    assert not any(token is Number.Integer and value == '42' for _, token, value in tokens)
    assert any(token is Number.Integer and value == '1' for _, token, value in tokens)


def test_indented_marker_stays_prose():
    source = '  < not_code = 42\n'
    assert list(LiterateHaskellLexer(litstyle='bird').get_tokens_unprocessed(source)) == [(0, Text, source)]


def test_public_api_normalizes_missing_newline():
    tokens = list(LiterateHaskellLexer().get_tokens('< example = 42'))
    assert ''.join(value for _, value in tokens) == '< example = 42\n'
    assert tokens[0] == (Comment.Special, '< ')
