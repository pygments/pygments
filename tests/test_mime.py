"""
    Pygments MIME lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.mime import MIMELexer


@pytest.mark.parametrize('newline', ['\n', '\r\n'])
@pytest.mark.parametrize('boundary', ['', ' \t', '""'])
def test_empty_boundary(newline, boundary):
    text = newline.join([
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
