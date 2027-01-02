"""
    Pygments HTML formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import os
import re
import tempfile
from io import StringIO
from os import path
from types import SimpleNamespace

import pytest

from pygments import highlight
from pygments.formatters import HtmlFormatter, NullFormatter, html as html_formatter
from pygments.lexers import PythonLexer
from pygments.style import Style
from pygments.token import Generic, Name, Token
from pygments.util import html_escape

TESTDIR = path.dirname(path.abspath(__file__))
TESTFILE = path.join(TESTDIR, 'test_html_formatter.py')


@pytest.mark.parametrize('value', ['\n', '\n\n', 'first\n\nlast'])
@pytest.mark.parametrize('noclasses', [False, True])
def test_styled_blank_lines(value, noclasses):
    class BlankLineStyle(Style):
        styles = {Generic.Output: 'bg:#abcdef'}

    formatter = HtmlFormatter(nowrap=True, noclasses=noclasses,
                              style=BlankLineStyle)
    output = StringIO()
    formatter.format([(Generic.Output, value)], output)
    opener = ('<span style="background-color: #ABCDEF">' if noclasses
              else '<span class="go">')
    parts = value.split('\n')
    if not parts[-1]:
        parts.pop()
    expected = ''.join(opener + part + '</span>\n'
                       for part in parts)
    assert output.getvalue() == expected


def test_blank_line_retains_its_own_token_type():
    formatter = HtmlFormatter(nowrap=True)
    output = StringIO()
    formatter.format([(Name, 'A'), (Generic.FST, '\n'),
                      (Generic.SND, '\n'), (Name, 'B')], output)
    assert '<span class="g g-SND"></span>\n' in output.getvalue()
    assert output.getvalue().count('\n') == 3


@pytest.mark.parametrize('ttype', [Token.Text, Token.Text.Whitespace])
@pytest.mark.parametrize('noclasses', [False, True])
def test_text_blank_lines_unchanged(ttype, noclasses):
    formatter = HtmlFormatter(nowrap=True, noclasses=noclasses)
    output = StringIO()
    formatter.format([(ttype, '\n\n')], output)
    assert output.getvalue() == '\n\n'


@pytest.mark.parametrize('noclasses', [False, True])
def test_python_blank_line_has_no_empty_span(noclasses):
    formatter = HtmlFormatter(nowrap=True, noclasses=noclasses)
    output = StringIO()
    formatter.format(PythonLexer().get_tokens('def f():\n    x = 1\n\n    return x\n'), output)
    result = output.getvalue()
    assert '<span></span>' not in result
    assert '<span class="w"></span>' not in result
    assert '<span style=' not in result.splitlines()[2]
    assert result.splitlines()[2] == ''


with open(TESTFILE, encoding='utf-8') as fp:
    tokensource = list(PythonLexer().get_tokens(fp.read()))


def test_correct_output():
    hfmt = HtmlFormatter(nowrap=True)
    houtfile = StringIO()
    hfmt.format(tokensource, houtfile)

    nfmt = NullFormatter()
    noutfile = StringIO()
    nfmt.format(tokensource, noutfile)

    stripped_html = re.sub('<.*?>', '', houtfile.getvalue())
    # The formatter escapes token values as element text content, where the
    # quote characters do not need escaping (quote=False), so compare against
    # text escaped the same way.
    escaped_text = html_escape(noutfile.getvalue(), quote=False)
    assert stripped_html == escaped_text


def test_quotes_in_token_text_are_not_escaped():
    # Token values are emitted as element text content, so " and ' are left
    # as-is (html.escape(..., quote=False)); only &, < and > are escaped.
    # This documents the behaviour introduced in PR #3185.
    fmt = HtmlFormatter(nowrap=True)
    outfile = StringIO()
    fmt.format([(Token.Text, 'a "b" \'c\' & <d>\n')], outfile)
    output = outfile.getvalue()

    assert '"b"' in output       # double quotes stay literal
    assert "'c'" in output       # single quotes stay literal
    assert '&quot;' not in output
    assert '&#x27;' not in output
    assert '&amp;' in output      # ampersand is still escaped
    assert '&lt;d&gt;' in output  # angle brackets are still escaped


def test_external_css():
    # test correct behavior
    # CSS should be in /tmp directory
    fmt1 = HtmlFormatter(full=True, cssfile='fmt1.css', outencoding='utf-8')
    # CSS should be in TESTDIR (TESTDIR is absolute)
    fmt2 = HtmlFormatter(full=True, cssfile=path.join(TESTDIR, 'fmt2.css'),
                         outencoding='utf-8')
    tfile = tempfile.NamedTemporaryFile(suffix='.html')
    fmt1.format(tokensource, tfile)
    try:
        fmt2.format(tokensource, tfile)
        assert path.isfile(path.join(TESTDIR, 'fmt2.css'))
    except OSError:
        # test directory not writable
        pass
    tfile.close()

    assert path.isfile(path.join(path.dirname(tfile.name), 'fmt1.css'))
    os.unlink(path.join(path.dirname(tfile.name), 'fmt1.css'))
    try:
        os.unlink(path.join(TESTDIR, 'fmt2.css'))
    except OSError:
        pass


def test_all_options():
    def check(optdict):
        outfile = StringIO()
        fmt = HtmlFormatter(**optdict)
        fmt.format(tokensource, outfile)

    for optdict in [
        dict(nowrap=True),
        dict(linenos=True, full=True),
        dict(linenos=True, linespans='L'),
        dict(hl_lines=[1, 5, 10, 'xxx']),
        dict(hl_lines=[1, 5, 10], noclasses=True),
    ]:
        check(optdict)

    for linenos in [False, 'table', 'inline']:
        for noclasses in [False, True]:
            for linenospecial in [0, 5]:
                for anchorlinenos in [False, True]:
                    optdict = dict(
                        linenos=linenos,
                        noclasses=noclasses,
                        linenospecial=linenospecial,
                        anchorlinenos=anchorlinenos,
                    )
                    check(optdict)


def test_linespans():
    outfile = StringIO()
    fmt = HtmlFormatter(linespans='L', anchorlinenos=True, linenos="inline")
    fmt.format(tokensource, outfile)
    html = outfile.getvalue()
    assert re.search(r"""<span id="L-1">\s*<a href="#L-1"><span\s*class="linenos">\s*1</span></a>""", html)


def test_lineanchors():
    optdict = dict(lineanchors="foo")
    outfile = StringIO()
    fmt = HtmlFormatter(**optdict)
    fmt.format(tokensource, outfile)
    html = outfile.getvalue()
    assert re.search("<pre>\\s*<span>\\s*</span>\\s*<a id=\"foo-1\" name=\"foo-1\" "
                     "href=\"#foo-1\" tabindex=\"-1\" aria-hidden=\"true\"></a>", html)


def test_lineanchors_with_linenos():
    # the empty anchor is hidden from assistive technology, and it is not a
    # link if the line numbers are
    outfile = StringIO()
    HtmlFormatter(lineanchors="foo", linenos=True).format(tokensource, outfile)
    assert '<a id="foo-1" name="foo-1" aria-hidden="true"></a>' in outfile.getvalue()


def test_lineanchors_with_startnum():
    optdict = dict(lineanchors="foo", linenostart=5)
    outfile = StringIO()
    fmt = HtmlFormatter(**optdict)
    fmt.format(tokensource, outfile)
    html = outfile.getvalue()
    assert re.search("<pre>\\s*<span>\\s*</span>\\s*<a id=\"foo-5\" name=\"foo-5\" href=\"#foo-5\" ", html)


def test_valid_output():
    # test all available wrappers
    fmt = HtmlFormatter(full=True, linenos=True, noclasses=True,
                        outencoding='utf-8')

    handle, pathname = tempfile.mkstemp('.html')
    with os.fdopen(handle, 'w+b') as tfile:
        fmt.format(tokensource, tfile)
    catname = os.path.join(TESTDIR, 'dtds', 'HTML4.soc')
    try:
        import subprocess
        po = subprocess.Popen(['nsgmls', '-s', '-c', catname, pathname],
                              stdout=subprocess.PIPE)
        ret = po.wait()
        output = po.stdout.read()
        po.stdout.close()
    except OSError:
        # nsgmls not available
        pass
    else:
        if ret:
            print(output)
        assert not ret, 'nsgmls run reported errors'

    os.unlink(pathname)


@pytest.mark.parametrize('linenos', ['inline', 'table'])
def test_noclasses_escapes_style_attributes(linenos):
    color = 'var(--accent,/*"A&B"*/red)'
    escaped_color = 'var(--accent,/*&quot;A&amp;B&quot;*/red)'

    class CustomStyle(Style):
        background_color = color
        highlight_color = color
        line_number_color = color
        line_number_special_background_color = color
        styles = {Name: color}

    fmt = HtmlFormatter(style=CustomStyle, noclasses=True, linenos=linenos, linenospecial=2,
                        hl_lines=[1], cssstyles=f'outline-color: {color}')
    outfile = StringIO()
    fmt.format(PythonLexer().get_tokens('hello\nworld\n'), outfile)
    output = outfile.getvalue()

    assert f'style="background: {escaped_color}; outline-color: {escaped_color}"' in output
    assert f'style="background-color: {escaped_color}"' in output
    assert f'style="color: {escaped_color}">hello</span>' in output
    assert f'style="color: {escaped_color}; background-color: transparent;' in output
    assert f'style="color: #000; background-color: {escaped_color};' in output
    assert f'.n {{ color: {color} }}' in fmt.get_style_defs()


def test_get_style_defs_contains_pre_style():
    style_defs = HtmlFormatter().get_style_defs().splitlines()
    assert style_defs[0] == 'pre { line-height: 125%; }'


def test_get_style_defs_contains_default_line_numbers_styles():
    style_defs = HtmlFormatter().get_style_defs().splitlines()

    assert style_defs[1] == (
        'td.linenos .normal '
        '{ color: inherit; background-color: transparent; padding-left: 5px; padding-right: 5px; }'
    )
    assert style_defs[2] == (
        'span.linenos '
        '{ color: inherit; background-color: transparent; padding-left: 5px; padding-right: 5px; margin-right: 3px; }'
    )


def test_get_style_defs_contains_style_specific_line_numbers_styles():
    class TestStyle(Style):
        line_number_color = '#ff0000'
        line_number_background_color = '#0000ff'
        line_number_special_color = '#00ff00'
        line_number_special_background_color = '#ffffff'

    style_defs = HtmlFormatter(style=TestStyle).get_style_defs().splitlines()

    assert style_defs[1] == (
        'td.linenos .normal '
        '{ color: #F00; background-color: #00F; padding-left: 5px; padding-right: 5px; }'
    )
    assert style_defs[2] == (
        'span.linenos '
        '{ color: #F00; background-color: #00F; padding-left: 5px; padding-right: 5px; margin-right: 3px; }'
    )
    assert style_defs[3] == (
        'td.linenos .special '
        '{ color: #0F0; background-color: #FFF; padding-left: 5px; padding-right: 5px; }'
    )
    assert style_defs[4] == (
        'span.linenos.special '
        '{ color: #0F0; background-color: #FFF; padding-left: 5px; padding-right: 5px; margin-right: 3px; }'
    )


def test_get_style_defs_allows_transparent_color():
    class TransparentStyle(Style):
        styles = {
            Name: 'transparent bg:transparent border:transparent',
        }

    ndef = TransparentStyle.token_style(Name, css_colors=True)
    assert ndef.color == 'transparent'
    assert ndef.bgcolor == 'transparent'
    assert ndef.border == 'transparent'

    assert (
        '.n { color: transparent; background-color: transparent; '
        'border: 1px solid transparent } /* Name */'
    ) in HtmlFormatter(style=TransparentStyle).get_style_defs()


@pytest.mark.parametrize(
    "formatter_kwargs, style_defs_args, assert_starts_with, assert_contains",
    [
        [{}, [], ".", []],
        [{"cssclass": "foo"}, [], ".foo .", []],
        [{"cssclass": "foo"}, [".bar"], ".bar .", []],
        [{"cssclass": "foo"}, [[".bar", ".baz"]], ".ba", [".bar .", ".baz ."]],
    ]
)
def test_get_token_style_defs_uses_css_prefix(
    formatter_kwargs, style_defs_args, assert_starts_with, assert_contains
):
    formatter = HtmlFormatter(**formatter_kwargs)

    for line in formatter.get_token_style_defs(*style_defs_args):
        assert line.startswith(assert_starts_with)
        for s in assert_contains:
            assert s in line


def test_get_background_style_defs_uses_multiple_css_prefixes():
    formatter = HtmlFormatter()

    lines = formatter.get_background_style_defs([".foo", ".bar"])
    assert lines[0].startswith(".foo .hll, .bar .hll {")
    assert lines[1].startswith(".foo , .bar {")


def test_get_style_defs_scopes_pre_and_line_numbers():
    formatter = HtmlFormatter(cssclass='code')
    styles = formatter.get_style_defs().splitlines()
    assert styles[0] == '.code pre { line-height: 125%; }'
    assert styles[1].startswith('.code td.linenos .normal {')
    assert styles[2].startswith('.code span.linenos {')
    assert styles[3].startswith('.code td.linenos .special {')
    assert styles[4].startswith('.code span.linenos.special {')

    styles = formatter.get_style_defs(['.one', '.two']).splitlines()
    assert styles[0] == '.one pre, .two pre { line-height: 125%; }'
    assert styles[2].startswith('.one span.linenos, .two span.linenos {')


def test_classprefix_for_line_numbers():
    code = 'a = 1\nb = 2\nc = 3\n'
    table = highlight(code, PythonLexer(), HtmlFormatter(
        linenos='table', linenospecial=2, classprefix='tok_'))
    assert '<td class="tok_linenos">' in table
    assert '<span class="tok_normal">' in table
    assert '<span class="tok_special">' in table

    inline = highlight(code, PythonLexer(), HtmlFormatter(
        linenos='inline', linenospecial=2, classprefix='tok_'))
    assert '<span class="tok_linenos">' in inline
    assert '<span class="tok_linenos tok_special">' in inline

    styles = HtmlFormatter(classprefix='tok_').get_style_defs('.code')
    assert '.code td.tok_linenos .tok_normal {' in styles
    assert '.code span.tok_linenos {' in styles
    assert '.code td.tok_linenos .tok_special {' in styles
    assert '.code span.tok_linenos.tok_special {' in styles


def test_classprefix_for_highlighted_lines():
    code = 'a = 1\nb = 2\nc = 3\n'
    formatter = HtmlFormatter(hl_lines=[2], classprefix='tok_')
    assert '<span class="tok_hll"><span class="tok_n">b</span>' in highlight(
        code, PythonLexer(), formatter)
    assert '.code .tok_hll {' in formatter.get_style_defs('.code')


def test_get_style_defs_scopes_background_to_cssclass():
    formatter = HtmlFormatter(cssclass="foo")

    assert ".foo { background:" in formatter.get_style_defs()
    assert formatter.get_style_defs() == formatter.get_style_defs(".foo")


def test_unicode_options():
    fmt = HtmlFormatter(title='Föö',
                        cssclass='bär',
                        cssstyles='div:before { content: \'bäz\' }',
                        encoding='utf-8')
    handle, pathname = tempfile.mkstemp('.html')
    with os.fdopen(handle, 'w+b') as tfile:
        fmt.format(tokensource, tfile)


def test_ctags():
    try:
        import ctags # noqa: F401
    except ImportError:
        # we can't check without the ctags module, but at least check the exception
        assert pytest.raises(
            RuntimeError, HtmlFormatter, tagsfile='tests/support/tags'
        )
    else:
        # this tagfile says that test_ctags() is on line 165, even if it isn't
        # anymore in the actual source
        fmt = HtmlFormatter(tagsfile='tests/support/tags', lineanchors='L',
                            tagurlformat='%(fname)s%(fext)s')
        outfile = StringIO()
        fmt.format(tokensource, outfile)
        assert '<a href="test_html_formatter.py#L-165">test_ctags</a>' \
            in outfile.getvalue()


def test_filename():
    optdict = dict(filename="test.py")
    outfile = StringIO()
    fmt = HtmlFormatter(**optdict)
    fmt.format(tokensource, outfile)
    html = outfile.getvalue()
    assert re.search("<span class=\"filename\">test.py</span><pre>", html)


def test_filename_none():
    fmt = HtmlFormatter(filename=None)
    assert fmt.filename == ''
    outfile = StringIO()
    fmt.format(tokensource, outfile)
    assert '<span class="filename">' not in outfile.getvalue()


def test_debug_token_types():
    fmt_nod_token_types = HtmlFormatter(debug_token_types=False)
    outfile_nod_token_types = StringIO()
    fmt_nod_token_types.format(tokensource, outfile_nod_token_types)
    html_nod_token_types = outfile_nod_token_types.getvalue()
    assert '<span class="n" title="Name">TESTDIR</span>' not in html_nod_token_types

    fmt_debug_token_types = HtmlFormatter(debug_token_types=True)
    outfile_debug_token_types = StringIO()
    fmt_debug_token_types.format(tokensource, outfile_debug_token_types)
    html_debug_token_types = outfile_debug_token_types.getvalue()
    assert '<span class="n" title="Name">TESTDIR</span>' in html_debug_token_types


def test_html_escape_attributes():
    """Test that HTML special characters in formatter option values are properly escaped."""

    fmt = HtmlFormatter(
        cssclass='bad<script>',
        cssstyles='color: "&"',
        filename='<file\'>.py',
        lineseparator='<br>',
        lineanchors='anchor"name',
        linespans='span&name',
    )
    assert fmt.cssclass == 'bad&lt;script&gt;'
    assert fmt.cssstyles == 'color: &quot;&amp;&quot;'
    assert fmt.filename == '&lt;file&#x27;&gt;.py'
    assert fmt.lineseparator == '&lt;br&gt;'
    assert fmt.lineanchors == 'anchor&quot;name'
    assert fmt.linespans == 'span&amp;name'

    """Test that None values for these options are handled gracefully."""

    fmt_none = HtmlFormatter(
        cssclass=None,
        cssstyles=None,
        filename=None,
        lineseparator=None,
        lineanchors=None,
        linespans=None,
    )
    assert fmt_none.cssclass == ''
    assert fmt_none.cssstyles == ''
    assert fmt_none.filename == ''
    assert fmt_none.lineseparator == ''
    assert fmt_none.lineanchors == ''
    assert fmt_none.linespans == ''


INJECTION = '"><b x="'
ESCAPED_INJECTION = '&quot;&gt;&lt;b x=&quot;'

# the options that are put into the output, and what is needed to see them there
OPTION_OUTPUTS = [
    ('title', {'full': True}),
    ('classprefix', {}),
    ('cssclass', {}),
    ('cssstyles', {}),
    ('prestyles', {}),
    ('filename', {}),
    ('lineseparator', {}),
    ('lineanchors', {}),
    ('linespans', {}),
]


def _format(tokens=((Token.Keyword, 'def\nx\n'),), **options):
    outfile = StringIO()
    HtmlFormatter(**options).format(tokens, outfile)
    return outfile.getvalue()


@pytest.mark.parametrize('option, extra', OPTION_OUTPUTS)
def test_options_are_escaped_by_default(option, extra):
    html = _format(**{option: INJECTION}, **extra)
    assert '<b x=' not in html
    assert ESCAPED_INJECTION in html


@pytest.mark.parametrize('option, extra', OPTION_OUTPUTS)
def test_raw_options(option, extra):
    html = _format(raw_options=True, **{option: INJECTION}, **extra)
    assert INJECTION in html
    assert ESCAPED_INJECTION not in html


def test_raw_options_none_values():
    with_none = {option: None for option, _ in OPTION_OUTPUTS}
    with_empty = {option: '' for option, _ in OPTION_OUTPUTS}
    assert (_format(raw_options=True, full=True, **with_none) ==
            _format(raw_options=True, full=True, **with_empty))


def test_cssfile_is_escaped_only_in_href():
    with tempfile.TemporaryDirectory() as tmpdir:
        cssfile = path.join(tmpdir, 'a&b.css')
        html = _format(full=True, cssfile=cssfile)
        assert path.exists(cssfile)
        raw_html = _format(full=True, cssfile=cssfile, raw_options=True)
    assert f'href="{cssfile.replace("&", "&amp;")}"' in html
    assert f'href="{cssfile}"' in raw_html


def _format_with_tag_file(monkeypatch, tag_file, **options):
    """Format a name that the (stubbed) tags file puts into the file `tag_file`."""
    class TagEntry(dict):
        pass

    class CTags:
        def __init__(self, filename):
            pass

        def find(self, entry, name, flags):
            entry['file'], entry['lineNumber'] = tag_file.encode(), 3
            return True

    monkeypatch.setattr(html_formatter, 'ctags',
                        SimpleNamespace(CTags=CTags, TagEntry=TagEntry))
    return _format([(Name, 'foo\n')], tagsfile='tags', **options)


@pytest.mark.parametrize('options', [{}, {'raw_options': True}])
def test_ctags_urls_are_always_escaped(monkeypatch, options):
    html = _format_with_tag_file(monkeypatch, 'dir/a&b.py', **options,
                                 tagurlformat='/%(path)s%(fname)s' + INJECTION)
    assert '<b x=' not in html
    assert f'href="/dir/a%26b{ESCAPED_INJECTION}#-3"' in html


@pytest.mark.parametrize('tag_file, href', [
    ('q"><img src=x onerror=alert(1)>.c', 'q%22%3E%3Cimg%20src%3Dx%20onerror%3Dalert%281%29%3E.c'),
    ('javascript:alert(1)%2F%2F.c', 'javascript%3Aalert%281%29%252F%252F.c'),
    ('a b/c.py', 'a%20b/c.py'),
])
def test_ctags_file_names_are_percent_encoded(monkeypatch, tag_file, href):
    html = _format_with_tag_file(monkeypatch, tag_file,
                                 tagurlformat='%(path)s%(fname)s%(fext)s')
    assert f'<a href="{href}#-3">foo' in html


@pytest.mark.parametrize('options', [{}, {'raw_options': True}])
def test_token_type_names_are_always_escaped(options):
    ttype = getattr(Name, 'Weird"><b y="')
    html = _format([(ttype, 'x\n')], debug_token_types=True, **options)
    assert '<b y=' not in html
    assert 'class="n n-Weird&quot;&gt;&lt;b y=&quot;"' in html
    assert 'title="Name.Weird&quot;&gt;&lt;b y=&quot;"' in html


@pytest.mark.parametrize('noclasses', [False, True])
def test_explicit_normal_font_styles(noclasses):
    class NormalStyle(Style):
        styles = {Name: 'nobold noitalic', Name.Function: '#123456'}

    formatter = HtmlFormatter(style=NormalStyle, nowrap=True,
                              noclasses=noclasses)
    output = StringIO()
    formatter.format([(Name.Function, 'function')], output)
    styles = output.getvalue() if noclasses else formatter.get_style_defs()
    assert 'font-weight: normal' in styles
    assert 'font-style: normal' in styles
    inherited_styles = formatter.class2style['nf'][0]
    assert 'font-weight: normal' in inherited_styles
    assert 'font-style: normal' in inherited_styles


def test_unspecified_font_styles_do_not_reset():
    class UnspecifiedStyle(Style):
        styles = {Name: '#123456'}

    styles = HtmlFormatter(style=UnspecifiedStyle).get_style_defs()
    assert 'font-weight: normal' not in styles
    assert 'font-style: normal' not in styles


def test_positive_font_styles_override_inherited_resets():
    class PositiveStyle(Style):
        styles = {Name: 'nobold noitalic', Name.Function: 'bold italic'}

    styles = HtmlFormatter(style=PositiveStyle).class2style['nf'][0]
    assert 'font-weight: bold' in styles
    assert 'font-style: italic' in styles
    assert 'normal' not in styles


def test_noinherit_stops_font_resets():
    class NoInheritStyle(Style):
        styles = {Name: 'nobold noitalic', Name.Function: 'noinherit #123456'}

    styles = HtmlFormatter(style=NoInheritStyle).class2style['nf'][0]
    assert 'normal' not in styles


def test_noinherit_preserves_root_font_resets():
    class RootStyle(Style):
        styles = {Token: 'nobold noitalic', Name.Function: 'noinherit #123456'}

    styles = HtmlFormatter(style=RootStyle).class2style['nf'][0]
    assert 'font-weight: normal' in styles
    assert 'font-style: normal' in styles


@pytest.mark.parametrize(('definition', 'expected', 'absent'), [
    ('nobold', 'font-weight: normal', 'font-style: normal'),
    ('noitalic', 'font-style: normal', 'font-weight: normal'),
])
def test_font_resets_are_independent(definition, expected, absent):
    class ResetStyle(Style):
        styles = {Name: definition}

    styles = HtmlFormatter(style=ResetStyle).class2style['n'][0]
    assert expected in styles
    assert absent not in styles


def test_font_reset_order_uses_resolved_style():
    class OrderedStyle(Style):
        styles = {Name: 'nobold bold noitalic italic'}

    styles = HtmlFormatter(style=OrderedStyle).class2style['n'][0]
    assert 'font-weight: bold' in styles
    assert 'font-style: italic' in styles
    assert 'normal' not in styles


@pytest.mark.parametrize('noclasses', [False, True])
def test_explicit_font_resets_override_bold_parent(noclasses):
    class ParentStyle(Style):
        styles = {Name: 'bold italic', Name.Function: 'nobold noitalic'}

    formatter = HtmlFormatter(style=ParentStyle, noclasses=noclasses,
                              nowrap=True)
    output = StringIO()
    formatter.format([(Name.Function, 'function')], output)
    styles = output.getvalue() if noclasses else formatter.class2style['nf'][0]
    assert 'font-weight: normal' in styles
    assert 'font-style: normal' in styles


def test_linenostep_width_uses_visible_numbers():
    """Hidden linenostep numbers must not pad the gutter (#2341)."""
    tokens = list(PythonLexer().get_tokens("import foo\n" * 13))
    for linenos in ("table", "inline"):
        outfile = StringIO()
        HtmlFormatter(linenos=linenos, linenostep=8).format(tokens, outfile)
        html = outfile.getvalue()
        assert "> 8<" not in html
        assert ">8<" in html


def test_linenos_width_still_pads_when_all_numbers_are_shown():
    tokens = list(PythonLexer().get_tokens("import foo\n" * 13))
    outfile = StringIO()
    HtmlFormatter(linenos="table").format(tokens, outfile)
    html = outfile.getvalue()
    assert "> 1<" in html
    assert ">13<" in html
