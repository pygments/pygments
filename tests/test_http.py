"""
    Pygments HTTP lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexers.textfmts import HttpLexer
from pygments.token import Text


def test_boundary_is_not_kept_for_the_next_text():
    lexer = HttpLexer()
    list(lexer.get_tokens(
        'HTTP/1.1 200 OK\nContent-Type: multipart/mixed; boundary=part\n\n'
        '--part\nContent-Type: application/json\n\n{"a": 1}\n--part--\n'))
    tokens = list(lexer.get_tokens('HTTP/1.1 200 OK\nX-Other: a\n\n--part\n'))
    assert tokens[-1] == (Text, '--part\n')
