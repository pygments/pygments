"""
    Pygments MIME lexer tests, also for the HTTP lexer that delegates to it
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.mime import MIMELexer
from pygments.lexers.textfmts import HttpLexer
from pygments.token import Text


@pytest.mark.parametrize('boundary', ['', ' \t', '""'])
def test_empty_boundary(boundary):
    text = '\n'.join([
        f'Content-Type: multipart/mixed; boundary={boundary}',
        '',
        'The body is kept.',
        '',
    ])
    lexer = MIMELexer()
    tokens = list(lexer.get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    assert lexer.boundary == ''


@pytest.mark.parametrize('boundary', ['', ' \t', '""'])
def test_empty_boundary_replaces_the_configured_one(boundary):
    lexer = MIMELexer(**{'Multipart-Boundary': 'configured'})
    list(lexer.get_tokens('Content-Type: multipart/mixed\n'))
    assert lexer.boundary == 'configured'

    list(lexer.get_tokens(f'Content-Type: multipart/mixed; boundary={boundary}\n'))
    assert lexer.boundary == ''


def test_http_boundary_is_not_kept_for_the_next_text():
    lexer = HttpLexer()
    list(lexer.get_tokens(
        'HTTP/1.1 200 OK\nContent-Type: multipart/mixed; boundary=part\n\n'
        '--part\nContent-Type: application/json\n\n{"a": 1}\n--part--\n'))
    tokens = list(lexer.get_tokens('HTTP/1.1 200 OK\nX-Other: a\n\n--part\n'))
    assert tokens[-1] == (Text, '--part\n')
