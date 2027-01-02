"""
    pygments.lexers.redis
    ~~~~~~~~~~~~~~~~~~~~~

    Lexer for Redis commands and ``redis-cli`` sessions.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re
from itertools import chain

from pygments.lexer import RegexLexer, bygroups, default, include, words
from pygments.token import Comment, Generic, Keyword, Name, Number, \
    Punctuation, String, Text, Whitespace

from pygments.lexers._redis_builtins import COMMANDS, KEY_SUBCOMMAND_PARENTS, \
    NO_KEY_COMMANDS, OPTIONS, SUBCOMMAND_PARENTS

__all__ = ['RedisLexer']

_COMMANDS = sorted(set(chain.from_iterable(COMMANDS.values())), reverse=True)
_END = r'(?=\s|$)'
_NUMBER = r'[-+]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][-+]?\d+)?'
_PROMPT = (r'(?:\[[\w:.]+\]:\d+|[\w.\-]+:\d+|redis(?:[^\S\n]+[^\s>]+)?'
           r'|not connected)(?:\[\d+\])?(?:\(TX\))?>')
_PROMPT_RE = re.compile(r'^' + _PROMPT + r'(?:[^\S\n]|$)', re.MULTILINE | re.IGNORECASE)
_PROMPT_COMMAND_RE = re.compile(
    r'^' + _PROMPT + r'[^\S\n]+(?:' + '|'.join(_COMMANDS) + r')(?=\s|$)',
    re.MULTILINE | re.IGNORECASE)
_NO_KEY = frozenset(NO_KEY_COMMANDS)
_KEY_COMMANDS = [c for c in _COMMANDS
                 if c not in _NO_KEY and c not in SUBCOMMAND_PARENTS]
_PLAIN_SUBCOMMAND_PARENTS = [c for c in SUBCOMMAND_PARENTS
                             if c not in KEY_SUBCOMMAND_PARENTS]


def _command_rules(push, args_only, set_args):
    def sub(parents, state):
        return (r'(' + '|'.join(parents) + r')([^\S\n]+)([a-z][\w-]*)' + _END,
                bygroups(Keyword, Whitespace, Keyword), state)
    return [
        (r'SET' + _END, Keyword, set_args),
        # Commands taking a sub-command, e.g. "CONFIG GET maxmemory"
        sub(KEY_SUBCOMMAND_PARENTS, push),
        sub(_PLAIN_SUBCOMMAND_PARENTS, args_only),
        (words(_KEY_COMMANDS, suffix=_END), Keyword, push),
        (words(NO_KEY_COMMANDS, suffix=_END), Keyword, args_only),
        (words(SUBCOMMAND_PARENTS, suffix=_END), Keyword, args_only),
    ]


class RedisLexer(RegexLexer):
    """
    Lexer for Redis commands, as typed into ``redis-cli`` or kept in a
    script file, including the prompt and the replies of a ``redis-cli``
    session.

    If the input contains ``redis-cli`` prompts, it is treated as a session
    and only the text right after a prompt is lexed as a command.
    """

    name = 'Redis'
    url = 'https://redis.io/'
    aliases = ['redis', 'redis-cli']
    filenames = ['*.redis']
    mimetypes = ['text/x-redis']
    version_added = '2.22'

    flags = re.IGNORECASE | re.MULTILINE

    tokens = {
        # Script file: every line is a command.
        'root': [
            include('common'),
            (r'^(' + _PROMPT + r')([^\S\n]*)',
             bygroups(Generic.Prompt, Whitespace)),
            include('replies'),
            *_command_rules(('args', 'key'), 'args', ('args', 'set-value', 'set-key')),
            default('args'),
        ],
        # redis-cli session: only the text after a prompt is a command.
        'session': [
            include('common'),
            (r'^(' + _PROMPT + r')([^\S\n]*)',
             bygroups(Generic.Prompt, Whitespace), 'command'),
            include('replies'),
            default('reply-args'),
        ],
        'command': [
            *_command_rules(('#pop', 'args', 'key'), ('#pop', 'args'),
                            ('#pop', 'args', 'set-value', 'set-key')),
            default(('#pop', 'args')),
        ],
        'common': [
            (r'\n', Whitespace),
            (r'[^\S\n]+', Whitespace),
            (r'^#.*$', Comment.Single),
        ],
        'replies': [
            (r'(\()(error)(\))(.*)$',
             bygroups(Punctuation, Generic.Error, Punctuation, Generic.Error)),
            (r'(\()(integer|double)(\))',
             bygroups(Punctuation, Keyword.Type, Punctuation)),
            (r'(\()(nil|empty (?:array|set|list(?: or set)?|hash)|true|false)(\))',
             bygroups(Punctuation, Keyword.Constant, Punctuation)),
            (r'(\d+)(\))', bygroups(Number.Integer, Punctuation)),
        ],
        'double-string': [
            (r'[^"\\\n]+', String.Double),
            (r'\\(?:x[0-9a-f]{2}|[^\n])', String.Escape),
            (r'"', String.Double, '#pop'),
            (r'\\', String.Double),
            default('#pop'),
        ],
        'single-string': [
            (r"[^'\\\n]+", String.Single),
            (r"\\'", String.Escape),
            (r"'", String.Single, '#pop'),
            (r'\\', String.Single),
            default('#pop'),
        ],
        # The first argument of a command is usually a key.
        'key': [
            (r'[^\S\n]+', Whitespace),
            (r'\n', Whitespace, '#pop:2'),
            (r'"', String.Double, ('#pop', 'double-string')),
            (r"'", String.Single, ('#pop', 'single-string')),
            (r'\S+', Name.Variable, '#pop'),
        ],
        'set-key': [
            (r'\n', Whitespace, '#pop:3'),
            include('key'),
        ],
        # SET's first argument after the key is a value, even if it is
        # spelled like an option such as NX or EX.
        'set-value': [
            (r'[^\S\n]+', Whitespace),
            (r'\n', Whitespace, '#pop:2'),
            (r'"', String.Double, ('#pop', 'double-string')),
            (r"'", String.Single, ('#pop', 'single-string')),
            (_NUMBER + _END, Number, '#pop'),
            (r'\S+', Text, '#pop'),
        ],
        'args': [
            (r'[^\S\n]+', Whitespace),
            (r'\n', Whitespace, '#pop'),
            include('arg-values'),
        ],
        'reply-args': [
            (r'[^\S\n]+', Whitespace),
            (r'\n', Whitespace, '#pop'),
            include('replies'),
            include('arg-values'),
        ],
        'arg-values': [
            (r'"', String.Double, 'double-string'),
            (r"'", String.Single, 'single-string'),
            (r'(?:[+-]?inf)' + _END, Number.Float),
            (r'\d+-(?:\d+|\*)' + _END, Number),
            (_NUMBER + _END, Number),
            (r'([(\[])(' + _NUMBER + r'|[+-]?inf)' + _END,
             bygroups(Punctuation, Number)),
            (r'([(\[])([^\s"\']+)', bygroups(Punctuation, String)),
            (r'[-+$>*@]' + _END, Punctuation),
            (r'(?-i:OK|QUEUED|PONG)' + _END, Keyword.Constant),
            (words(OPTIONS, suffix=_END), Keyword.Pseudo),
            (r'\S+', Text),
        ],
    }

    def get_tokens_unprocessed(self, text, stack=('root',)):
        if stack == ('root',) and _PROMPT_RE.search(text):
            stack = ('root', 'session')
        return super().get_tokens_unprocessed(text, stack)

    def analyse_text(text):
        if _PROMPT_COMMAND_RE.search(text):
            return 0.2
