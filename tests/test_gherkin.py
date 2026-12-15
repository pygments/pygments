"""
    Tests for the Gherkin lexer
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.testing import GherkinLexer
from pygments.token import Keyword, Name


@pytest.mark.parametrize('indent', ['', '  ', '\t'])
@pytest.mark.parametrize('keyword', ['Feature', 'Fonctionnalité'])
def test_feature_heading(indent, keyword):
    text = f'{indent}{keyword}: Search\n'
    expected = []
    if indent:
        expected.append((Name.Function, indent))
    expected.extend([
        (Keyword, keyword),
        (Keyword, ':'),
        (Name.Function, ' Search'),
        (Name.Function, '\n'),
    ])

    assert list(GherkinLexer().get_tokens(text)) == expected
