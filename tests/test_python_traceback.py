"""Tests for Python traceback highlighting."""

import pytest

from pygments.lexers.python import PythonTracebackLexer
from pygments.token import Generic


@pytest.mark.parametrize('exception', ['ValueError', 'Échec', '例外', '例外.Échec'])
def test_exception_without_message(exception):
    traceback = f'Traceback (most recent call last):\n{exception}\n'

    assert (Generic.Error, exception) in list(PythonTracebackLexer().get_tokens(traceback))
