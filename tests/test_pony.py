from pygments.lexers.pony import PonyLexer
from pygments.token import Comment


def test_annotation_in_final_comment_without_newline():
    source = '// \\nodoc\\'
    assert list(PonyLexer(ensurenl=False).get_tokens(source)) == [(Comment.Single, source)]
