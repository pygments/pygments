"""Tests for Turtle namespace declarations."""

import pytest

from pygments.lexers.rdf import TurtleLexer
from pygments.token import Keyword, Name


@pytest.mark.parametrize(('directive', 'prefix'), [
    ('@prefix', 'ex.v1'),
    ('PREFIX', 'école'),
])
def test_turtle_prefix_declaration(directive, prefix):
    terminator = ' .' if directive == '@prefix' else ''
    source = f'{directive} {prefix}: <https://example.org/>{terminator}\n'
    tokens = list(TurtleLexer().get_tokens(source))
    assert tokens[0] == (Keyword, directive)
    assert tokens[2] == (Name.Namespace, prefix + ':')
