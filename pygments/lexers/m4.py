"""
    pygments.lexers.m4
    ~~~~~~~~~~~~~~~~~~

    Lexer for the M4 macro processor.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, words
from pygments.token import Comment, Name, Number, Punctuation, String, \
    Text, Whitespace

__all__ = ['M4Lexer']


class M4Lexer(RegexLexer):
    """
    For the M4 macro processor.

    The lexer knows the default quotes and the default comment character.
    """

    name = 'M4'
    aliases = ['m4']
    filenames = ['*.m4']
    url = 'https://www.gnu.org/software/m4/'
    version_added = '2.22'

    # The builtin macros of GNU M4.
    _builtins = (
        '__file__', '__gnu__', '__line__', '__os2__', '__program__',
        '__unix__', '__windows__', 'builtin', 'changecom', 'changequote',
        'debugfile', 'debugmode', 'decr', 'define', 'defn', 'divert',
        'divnum', 'dumpdef', 'errprint', 'esyscmd', 'eval', 'format', 'ifdef',
        'ifelse', 'include', 'incr', 'index', 'indir', 'len', 'm4exit',
        'm4wrap', 'maketemp', 'mkstemp', 'patsubst', 'popdef', 'pushdef',
        'regexp', 'shift', 'sinclude', 'substr', 'syscmd', 'sysval',
        'traceoff', 'traceon', 'translit', 'undefine', 'undivert',
    )

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'#.*', Comment.Single),
            # ``dnl`` discards the rest of the line, with the newline
            (r'\bdnl\b.*\n?', Comment.Single),
            (r'`', String, 'quote'),
            (words(_builtins, prefix=r'\b', suffix=r'\b'), Name.Builtin),
            (r'([^\W\d]\w*)(\()', bygroups(Name.Function.Call, Punctuation)),
            (r'[^\W\d]\w*', Text),
            (r'\$(?:\d+|[#*@])', Name.Variable),
            (r'\d+', Number.Integer),
            (r'[(),]', Punctuation),
            (r'[^\w\s#`(),$]+|\$', Text),
        ],
        # A quoted string can have quotes in it and ends at the end of the
        # text if it is not closed.
        'quote': [
            (r"[^`']+", String),
            (r'`', String, '#push'),
            (r"'", String, '#pop'),
        ],
    }
