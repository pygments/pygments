"""
    Pygments ANTLR lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexers.parsers import AntlrLexer


def test_token_without_semicolon_and_many_spaces():
    # used to take about a minute
    source = 'tokens A' + ' ' * 4000
    tokens = list(AntlrLexer().get_tokens(source))
    # every character is in a token
    assert ''.join(value for _, value in tokens) == source + '\n'
