import pytest

from pygments.lexers import get_lexer_by_name


@pytest.mark.parametrize('alias', ['rconsole', 'rout'])
@pytest.mark.parametrize('text', [
    '> x <- 1\n',
    'R version banner\n',
    'R version banner\n> x <- 1\n[1] 1\n',
    '> x <- 1\n[1] 1\n> x + 1\n[1] 2\n',
    '[1] 1\n> x\n',
    'R version \u03b1\n> x <- c(1,\n+ 2)\n[1] 1 2\n> x\n',
])
def test_rconsole_absolute_offsets(alias, text):
    tokens = list(get_lexer_by_name(alias).get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    offset = 0
    for index, _, value in tokens:
        assert index == offset
        assert text[index:index + len(value)] == value
        offset += len(value)
    assert offset == len(text)
