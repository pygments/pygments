"""
    Python Traceback Tests
    ~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.python import PythonConsoleLexer, PythonTracebackLexer
from pygments.token import Name, Number


@pytest.mark.parametrize('lexer, text', [
    (PythonTracebackLexer, 'Traceback (most recent call last):\n  File "x.py", line 3, in f'),
    (PythonTracebackLexer, '  File "x.py", line 3'),
    (PythonConsoleLexer, '>>> :\n  File "<stdin>", line 1'),
])
def test_file_line_at_end(lexer, text):
    # Used to loop forever: a "File" line without a line end at the end of
    # the text.
    tokens = list(lexer().get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    assert tokens[-1][1] in (Name, Number)
