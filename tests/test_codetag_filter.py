"""
    Literal code tag filter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.filters import CodeTagFilter
from pygments.lexers import PythonLexer
from pygments.token import Comment, Name, String


@pytest.mark.parametrize('token', [Comment.Single, String.Doc])
@pytest.mark.parametrize('tag,message', [
    ('TODO:', 'TODO:fix this'),
    ('TODO:', 'TODO: check this'),
    ('@todo', '@todo check this'),
    ('FIXME(user):', 'FIXME(user):review'),
    ('FIXME(user):', 'FIXME(user): review'),
    ('[NOTE]', '[NOTE]details'),
    ('!!!', '!!! attention'),
    ('TODO', 'TODO: check this'),
])
def test_literal_code_tags(token, tag, message):
    text = 'prefix ' + message
    tokens = list(CodeTagFilter(codetags=[tag]).filter(None, [(token, text)]))
    assert [value for kind, value in tokens if kind is Comment.Special] == [tag]
    assert ''.join(value for _, value in tokens) == text


@pytest.mark.parametrize('text', ['NOTODO', 'TODOS', '_TODO', 'TODO_'])
def test_default_word_boundaries_are_preserved(text):
    source = [(Comment.Single, text)]
    assert list(CodeTagFilter(codetags=['TODO']).filter(None, source)) == source


@pytest.mark.parametrize('tags', [[], ['']])
def test_empty_tag_list_is_a_noop(tags):
    source = [(Comment.Single, 'nothing to mark')]
    assert list(CodeTagFilter(codetags=tags).filter(None, source)) == source


@pytest.mark.parametrize('token', [Name, String.Double, Comment.Preproc])
def test_non_comment_tokens_remain_unchanged(token):
    source = [(token, 'TODO: check')]
    assert list(CodeTagFilter(codetags=['TODO:']).filter(None, source)) == source


@pytest.mark.parametrize('token', [Comment.Single, String.Doc])
def test_default_tags(token):
    text = 'XXX TODO FIXME BUG NOTE'
    tokens = list(CodeTagFilter().filter(None, [(token, text)]))
    assert [value for kind, value in tokens if kind is Comment.Special] == text.split()


@pytest.mark.parametrize('tag', ['TODO:', '@todo'])
def test_public_python_lexer_filter(tag):
    lexer = PythonLexer()
    lexer.add_filter('codetagify', codetags=[tag])
    text = '# ' + tag + ' check\n'
    tokens = list(lexer.get_tokens(text))
    assert [value for kind, value in tokens if kind is Comment.Special] == [tag]
    assert ''.join(value for _, value in tokens) == text


def test_custom_tag_keeps_its_word_edge_boundary():
    source = [(Comment.Single, '# @todos check')]
    assert list(CodeTagFilter(codetags=['@todo']).filter(None, source)) == source


@pytest.mark.parametrize('tags', [['TODO', 'TODO:'], ['TODO:', 'TODO']])
def test_longest_matching_tag_wins(tags):
    text = '# TODO: x TODO:fix TODO'
    tokens = list(CodeTagFilter(codetags=tags).filter(None, [(Comment.Single, text)]))
    assert [value for kind, value in tokens if kind is Comment.Special] == [
        'TODO:', 'TODO:', 'TODO',
    ]
    assert ''.join(value for _, value in tokens) == text


@pytest.mark.parametrize('token', [Comment.Single, String.Doc])
def test_punctuation_tag_after_word_character(token):
    text = 'mail me@todo.org _@todo é@todo (@todo)'
    tokens = list(CodeTagFilter(codetags=['@todo']).filter(None, [(token, text)]))
    assert tokens == [
        (token, 'mail me@todo.org _@todo é@todo ('),
        (Comment.Special, '@todo'),
        (token, ')'),
    ]
