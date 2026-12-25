import bz2
import gzip

from pygments import highlight
from pygments.formatters import HtmlFormatter, RawTokenFormatter
from pygments.lexers import PythonLexer, RawTokenLexer


def test_raw_token():
    code = "2 + α"
    raw = highlight(code, PythonLexer(), RawTokenFormatter())
    html = highlight(code, PythonLexer(), HtmlFormatter())

    assert highlight(raw, RawTokenLexer(), RawTokenFormatter()) == raw
    assert highlight(raw, RawTokenLexer(), HtmlFormatter()) == html
    assert highlight(raw.decode(), RawTokenLexer(), HtmlFormatter()) == html

    raw_gz = highlight(code, PythonLexer(), RawTokenFormatter(compress="gz"))
    assert gzip.decompress(raw_gz) == raw
    assert highlight(raw_gz, RawTokenLexer(compress="gz"), RawTokenFormatter()) == raw
    assert (
        highlight(
            raw_gz.decode("latin1"), RawTokenLexer(compress="gz"), RawTokenFormatter()
        )
        == raw
    )

    raw_bz2 = highlight(code, PythonLexer(), RawTokenFormatter(compress="bz2"))
    assert bz2.decompress(raw_bz2) == raw
    assert highlight(raw_bz2, RawTokenLexer(compress="bz2"), RawTokenFormatter()) == raw
    assert (
        highlight(
            raw_bz2.decode("latin1"), RawTokenLexer(compress="bz2"), RawTokenFormatter()
        )
        == raw
    )


def test_invalid_raw_token():
    # These should not throw exceptions.
    assert (
        highlight("Tolkien", RawTokenLexer(), RawTokenFormatter())
        == b"Token.Error\t'Tolkien\\n'\n"
    )
    assert (
        highlight("Tolkien\t'x'", RawTokenLexer(), RawTokenFormatter())
        == b"Token\t'x'\n"
    )
    assert (
        highlight("Token.Text\t42", RawTokenLexer(), RawTokenFormatter())
        == b"Token.Error\t'Token.Text\\t42\\n'\n"
    )
    assert (
        highlight("Token.Text\t'", RawTokenLexer(), RawTokenFormatter())
        == b'Token.Error\t"Token.Text\\t\'\\n"\n'
    )
    assert (
        highlight("Token.Text\t'α'", RawTokenLexer(), RawTokenFormatter())
        == b"Token.Text\t'\\u03b1'\n"
    )
    assert (
        highlight("Token.Text\tu'α'", RawTokenLexer(), RawTokenFormatter())
        == b"Token.Text\t'\\u03b1'\n"
    )
    assert (
        highlight(b"Token.Text\t'\xff'", RawTokenLexer(), RawTokenFormatter())
        == b"Token.Text\t'\\xff'\n"
    )


def test_raw_token_non_identifier_token_name():
    # A token name component is copied verbatim into the formatter output (the
    # HTML class attribute, the \PY{...} argument in LaTeX), so a component
    # that is not an identifier must not be turned into a token type.
    line = 'Token.A" onmouseover="x\t\'v\''
    assert (
        highlight(line, RawTokenLexer(), RawTokenFormatter())
        == b'Token.Error\t\'Token.A" onmouseover="x\\t\\\'v\\\'\\n\'\n'
    )
    assert '<span class="err">' in highlight(line, RawTokenLexer(), HtmlFormatter())


def test_raw_token_error_color():
    # ``error_color`` wraps Error tokens in an ANSI color. The output stream is
    # binary, so the colorized line must stay bytes (regression test for the
    # ``str``/``bytes`` mix that crashed the formatter).
    from pygments.console import codes

    out = highlight("$", PythonLexer(), RawTokenFormatter(error_color="red"))
    assert out == (
        codes["red"].encode()
        + b"Token.Error\t'$'\n"
        + codes["reset"].encode()
        + b"Token.Text.Whitespace\t'\\n'\n"
    )
