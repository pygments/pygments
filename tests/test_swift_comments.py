"""
    Pygments Swift comment tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.objective import SwiftLexer
from pygments.token import Comment, Keyword, Name, String


@pytest.mark.parametrize('comment', [
    '/**/', '/***/', '/****/', '/* text **/', '/* text ***/',
    '/* / */', '/* // */', '/* /// */', '/* * */', '/* ** */',
    '/* outer /* inner */ end */',
    '/* outer /***/ end */',
    '/* outer //* inner */ end */',
    '/* outer ///* inner */ end */',
    '/* outer /* inner **/ end */',
    '/* outer /* inner ***/ end */',
    '/* outer /***/ /* inner **/ end */',
    '/* outer /* middle //* inner **/ end */ end */',
    '/* outer\n//* inner\n**/ end\n*/',
    '/* "quoted" **/',
])
@pytest.mark.parametrize('ending', ['', '\n'])
def test_multiline_comment_delimiters(comment, ending):
    # Quotes have no special meaning inside comments. Avoid them in the
    # following code so that every comment token must belong to the prefix.
    source = f'{comment}\nlet value = 1{ending}'
    tokens = list(SwiftLexer(stripnl=False, ensurenl=False).get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    assert (Keyword.Declaration, 'let') in tokens
    assert (Name.Variable, 'value') in tokens
    assert ''.join(value for token, value in tokens if token in Comment) == comment


@pytest.mark.parametrize('source', [
    'let value = "/* **/"\n',
    '// /***/ is text\nlet value = 1\n',
    '/* unterminated **',
    '/* outer /* still nested */',
])
def test_comment_controls(source):
    tokens = list(SwiftLexer(stripnl=False, ensurenl=False).get_tokens(source))
    assert ''.join(value for _, value in tokens) == source
    if source.startswith('let'):
        assert not any(token in Comment for token, _ in tokens)
        assert any(token in String for token, _ in tokens)
    elif source.startswith('//'):
        assert (Keyword.Declaration, 'let') in tokens
    else:
        assert all(token in Comment for token, _ in tokens)
