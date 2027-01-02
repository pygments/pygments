"""Tests for BibTeX field-only snippets."""

from pygments.lexer import LexerContext
from pygments.lexers.bibtex import BibTeXLexer
from pygments.token import Comment


def test_inline_fields_match_entry():
    source = 'author={Braun, Jan}, title="A {nested} title", year=2026'
    prefix = '@article{key,'
    lexer = BibTeXLexer(startinline=True)
    actual = list(lexer.get_tokens_unprocessed(source))
    expected = [(i - len(prefix), token, value)
                for i, token, value in BibTeXLexer().get_tokens_unprocessed(prefix + source + '}')
                if len(prefix) <= i < len(prefix) + len(source)]
    assert actual == expected


def test_default_and_explicit_context():
    source = 'author={A}'
    expected = [(0, Comment, source)]
    assert list(BibTeXLexer().get_tokens_unprocessed(source)) == expected
    context = LexerContext(source, 0)
    assert list(BibTeXLexer(startinline=True).get_tokens_unprocessed(context=context)) == expected
