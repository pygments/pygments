from pygments.lexers.diff import DiffLexer
from pygments.token import Generic, Keyword, Name, String


def test_diff_with_code_highlighting():
    text = (
        '--- a/example.py\n+++ b/example.py\n'
        '@@ -1,2 +1,2 @@\n'
        '-def old():\n+def new():\n     return 1\n'
        '--- a/other.py\n+++ b/other.py\n'
        '@@ -0,0 +1 @@\n+import sys\n'
    )
    tokens = list(DiffLexer(language='python').get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    for offset, _, value in tokens:
        assert text[offset:offset + len(value)] == value

    assert (text.index('-def'), Generic.Deleted, '-') in tokens
    assert (text.index('+def'), Generic.Inserted, '+') in tokens
    assert (text.index('old'), Name.Function, 'old') in tokens
    assert (text.index('new'), Name.Function, 'new') in tokens
    assert (text.index('return'), Keyword, 'return') in tokens
    assert any(token is Generic.Inserted and value == '+++ b/other.py'
               for _, token, value in tokens)


def test_diff_keeps_multiline_lexer_state_separate_for_each_side():
    text = '@@ -1,2 +1,2 @@\n-value = """old\n+value = 1\n context\n'
    tokens = list(DiffLexer(language='python').get_tokens_unprocessed(text))
    assert any(token in String and value == 'old' for _, token, value in tokens)
    assert (text.index('context'), Name, 'context') in tokens
    assert ''.join(value for _, _, value in tokens) == text
