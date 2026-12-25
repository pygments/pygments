import pytest

from pygments.lexers.c_cpp import CLexer, CppLexer
from pygments.token import Comment, Keyword, Whitespace


@pytest.mark.parametrize('lexer', [CLexer, CppLexer])
def test_directive_newlines(lexer):
    source = '#include <string.h>  \n#define PI 3.14159265\n'
    tokens = list(lexer().get_tokens(source))
    assert [kind for kind, text in tokens if text == '\n'] == [Whitespace, Whitespace]


@pytest.mark.parametrize('lexer', [CLexer, CppLexer])
@pytest.mark.parametrize('literal, comment', [
    ("'a\"'", '// "note"'),
    ("'\"a'", '/* " \nmore */'),
    ("'\"\\\n'", '// "note"'),
    ("'\"\\\n'", '/* " \nmore */'),
    ("'\\\n\"'", '// "ok"'),
])
def test_directive_comment_after_character(lexer, literal, comment):
    source = f'#define X {literal} {comment}\nint n;\n'
    tokens = list(lexer().get_tokens(source))
    kind = Comment.Single if comment.startswith('//') else Comment.Multiline
    assert [text.rstrip('\n') for token, text in tokens if token is kind] == [comment]
    assert (Keyword.Type, 'int') in tokens
