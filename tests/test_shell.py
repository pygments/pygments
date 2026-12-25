"""
    Pygments shell lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.shell import BashSessionLexer
from pygments.token import Generic


@pytest.mark.parametrize('ending', ['', '\n'])
def test_session_final_output(ending):
    text = '$ ls\nfile.txt' + ending
    tokens = list(BashSessionLexer().get_tokens_unprocessed(text))
    assert tokens[-1] == (5, Generic.Output, 'file.txt' + ending)
