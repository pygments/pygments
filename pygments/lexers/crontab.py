"""
    pygments.lexers.crontab
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for Unix crontab files.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, using, this
from pygments.token import Comment, Keyword, Name, Number, Operator, Punctuation, String, Text, Whitespace

__all__ = ['CrontabLexer']


class CrontabLexer(RegexLexer):
    """
    For Unix crontab files, including environment settings and common
    ``@daily``-style shortcuts.

    The first five fields of a job are highlighted as its schedule. The rest
    of the line is highlighted as a command, without interpreting shell
    syntax. In system crontabs this includes the username. Unescaped percent
    signs separate the command from its standard input, even inside quotes.
    """

    name = 'Crontab'
    aliases = ['crontab', 'cron']
    filenames = ['crontab', '*.crontab']
    mimetypes = []
    url = 'https://man7.org/linux/man-pages/man5/crontab.5.html'
    version_added = '2.22'

    _field = r'([^\s]+)([ \t]+)'

    tokens = {
        'root': [
            (r'[ \t]+', Whitespace),
            (r'#.*', Comment.Single),
            (r'([A-Za-z_][\w]*)([ \t]*)(=)([ \t]*)([^\n]*)',
             bygroups(Name.Variable, Whitespace, Operator, Whitespace, String)),
            (r'(-?)(@(?:reboot|yearly|annually|monthly|weekly|daily|midnight|hourly))([ \t]+)([^\n]*)',
             bygroups(Operator, Keyword, Whitespace, using(this, state='command'))),
            (r'(-?)' + _field * 5 + r'([^\n]*)',
             bygroups(Operator,
                      using(this, state='field'), Whitespace,
                      using(this, state='field'), Whitespace,
                      using(this, state='field'), Whitespace,
                      using(this, state='field'), Whitespace,
                      using(this, state='field'), Whitespace,
                      using(this, state='command'))),
            (r'\n', Whitespace),
            (r'[^\n]+', Text),
        ],
        'field': [
            (r'\d+', Number.Integer),
            (r'[*~/\-]+', Operator),
            (r',', Punctuation),
            (r'[A-Za-z]+', Name.Constant),
            (r'.', Text),
        ],
        'command': [
            (r'\\[^\n]', String.Escape),
            (r'%', Punctuation, 'stdin'),
            (r'[^\\%\n]+', String),
            (r'\\', String),
        ],
        'stdin': [
            (r'\\+%?', String.Escape),
            (r'%', Punctuation),
            (r'[^\\%\n]+', String.Other),
        ],
    }
