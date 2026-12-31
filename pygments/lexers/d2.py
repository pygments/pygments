"""
    pygments.lexers.d2
    ~~~~~~~~~~~~~~~~~~

    Lexer for the D2 diagram scripting language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, default, include, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace
from pygments.util import ClassNotFound

__all__ = ['D2Lexer']

# Characters that end an unquoted key. A single ``-`` is allowed inside
# a key (``stroke-width``, ``my-node``), but ``--``, ``->`` and ``-*``
# start an edge.
_KEY_CHAR = r'[^\s#;\[\]{}|$\'":.<>*&()\\-]'
_KEY_UNIT = _KEY_CHAR + r'|-(?![->*])|\\.'
_UNQUOTED_KEY = (r'(?:' + _KEY_UNIT + r')(?:' + _KEY_UNIT +
                 r'|[ \t]+(?=' + _KEY_CHAR + r'|\\))*')

# Unquoted string values run until a comment, separator or bracket.
_UNQUOTED_VALUE = (r'[^\s#;\[\]{}$\\|\'"][^\s#;\[\]{}$\\]*'
                   r'(?:[ \t]+[^\s#;\[\]{}$\\]+)*')

# A scalar value (number, boolean, null) must be the whole value.
_VALUE_END = r'(?=[ \t]*(?:$|[;#\]}]))'


class D2Lexer(RegexLexer):
    """
    For D2, a declarative language for diagrams.
    """

    name = 'D2'
    url = 'https://d2lang.com'
    aliases = ['d2']
    filenames = ['*.d2']
    mimetypes = []
    version_added = '2.22'

    def _handle_block_string(self, match):
        """
        Block strings such as ``|md ... |`` or ``|||go ... |||``. The tag
        after the opening pipes selects the language of the contents.
        """
        from pygments.lexers import get_lexer_by_name

        yield match.start(1), String.Delimiter, match.group(1)
        tag = match.group(3) or 'md'
        lexer = None
        if tag == 'd2':
            lexer = self
        else:
            try:
                lexer = get_lexer_by_name(tag)
            except ClassNotFound:
                pass
        code = match.group(4)
        if lexer is None:
            yield match.start(4), String, code
        else:
            offset = match.start(4)
            for index, token, value in lexer.get_tokens_unprocessed(code):
                yield index + offset, token, value
        # a block string without its end goes to the end of the text
        if match.group(5):
            yield match.start(5), String.Delimiter, match.group(5)

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            include('comments'),
            (r';', Punctuation),
            (r'\{', Punctuation, '#push'),
            (r'\}', Punctuation, '#pop'),
            (r'(\.\.\.)(\$\{)', bygroups(Operator, String.Interpol),
             'substitution'),
            (r'(\.\.\.)(@)([^\s#;\[\]{}]+)',
             bygroups(Operator, Operator, Name.Namespace)),
            (r':', Punctuation, 'value'),
            # Edge references such as (a -> b)[0] or (a -> b)[*]
            (r'(\))(\[)([0-9_]+)(\])',
             bygroups(Punctuation, Punctuation, Number.Integer, Punctuation)),
            (r'(\))(\[)(\*)(\])',
             bygroups(Punctuation, Punctuation, Operator, Punctuation)),
            (r'[()]', Punctuation),
            (r'\.', Punctuation),
            (r'\*\*?|!?&', Operator),
            (r'"(?:[^"\\\n]|\\.)*"?', Name.Tag),
            (r"'(?:[^'\\\n]|\\.)*'?", Name.Tag),
            (words((
                'grid-gap', 'vertical-gap', 'horizontal-gap', 'classes',
                'direction', 'grid-columns', 'grid-rows', 'text-transform',
                'shape', 'layers', 'steps', 'tooltip', 'font', 'bold',
                'italic', 'underline', 'top', 'left', 'icon', 'constraint',
                'near', 'opacity', 'stroke', 'fill-pattern', 'fill', 'filled',
                'stroke-width', 'width', 'height', 'double-border',
                'border-radius', 'source-arrowhead', 'target-arrowhead',
                'link', 'stroke-dash', 'font-size', 'font-color', 'shadow',
                'multiple', '3d', 'animated', 'class', 'label', 'style',
                'vars', 'scenarios', 'layout', 'annotation',
                'elk-layer-constraint', 'grid-map'),
                suffix=r'(?=[ \t]*(?:$|[#;\[\]{}|$\'":.<>*&()]|-[->*]))'),
             Keyword),
            (_UNQUOTED_KEY, Name.Tag),
            (r'[<>-]+', Operator),
        ],
        'comments': [
            (r'"""', Comment.Multiline, 'block-comment'),
            (r'#.*?$', Comment.Single),
        ],
        'block-comment': [
            (r'[^"]+', Comment.Multiline),
            (r'"""', Comment.Multiline, '#pop'),
            (r'"', Comment.Multiline),
        ],
        'value': [
            (r'[ \t]+', Whitespace),
            (r'(?s)(\|([^\w\s]{0,8})(\w{0,32}))(\s.*?)(?:(\2\|)|\Z)',
             _handle_block_string),
            (r'\{', Punctuation, 'root'),
            (r'\[', Punctuation, 'array'),
            include('scalars'),
            (_UNQUOTED_VALUE, String),
            # Stray characters that do not start a token on their own.
            (r'[^\s;#\]}]', String),
            default('#pop'),
        ],
        'array': [
            (r'\s+', Whitespace),
            include('comments'),
            (r';', Punctuation),
            (r'\]', Punctuation, '#pop'),
            (r'(\.\.\.)(\$\{)', bygroups(Operator, String.Interpol),
             'substitution'),
            (r'(\.\.\.)(@)([^\s#;\[\]{}]+)',
             bygroups(Operator, Operator, Name.Namespace)),
            include('scalars'),
            (_UNQUOTED_VALUE, String),
            (r'[^\s;#\]]', String),
        ],
        'scalars': [
            (r'"', String.Double, 'double-string'),
            (r"'", String.Single, 'single-string'),
            (r'\$\{', String.Interpol, 'substitution'),
            (r'(@)([^\s#;\[\]{}]+)', bygroups(Operator, Name.Namespace)),
            (r'(true|false|null)' + _VALUE_END, Keyword.Constant),
            (r'[+-]?0[xX][0-9a-fA-F_]+' + _VALUE_END, Number.Hex),
            (r'[+-]?0[bB][01_]+' + _VALUE_END, Number.Bin),
            (r'[+-]?0[oO][0-7_]+' + _VALUE_END, Number.Oct),
            (r'[+-]?(?:[0-9_]*\.[0-9_]+(?:[eE][+-]?[0-9_]+)?|'
             r'[0-9_]+[eE][+-]?[0-9_]+)' + _VALUE_END, Number.Float),
            (r'[+-]?[0-9_]+' + _VALUE_END, Number.Integer),
        ],
        'double-string': [
            (r'[^"\\$\n]+', String.Double),
            (r'\\[\s\S]', String.Escape),
            (r'\$\{', String.Interpol, 'substitution'),
            (r'\$', String.Double),
            (r'"', String.Double, '#pop'),
            default('#pop'),
        ],
        'single-string': [
            (r"[^'\\\n]+", String.Single),
            (r'\\[\s\S]', String.Escape),
            (r"'", String.Single, '#pop'),
            default('#pop'),
        ],
        'substitution': [
            (r'\}', String.Interpol, '#pop'),
            (r'\.', Punctuation),
            (r'[^}.\s]+', Name.Variable),
            (r'\s+', Whitespace),
        ],
    }
