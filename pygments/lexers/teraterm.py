"""
    pygments.lexers.teraterm
    ~~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for Tera Term macro files.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re

from pygments.lexer import RegexLexer, include, bygroups, words
from pygments.token import Text, Comment, Operator, Name, String, \
    Number, Keyword, Error

__all__ = ['TeraTermLexer']


class TeraTermLexer(RegexLexer):
    """
    For Tera Term macro source code.
    """
    name = 'Tera Term macro'
    url = 'https://ttssh2.osdn.jp/'
    aliases = ['teratermmacro', 'teraterm', 'ttl']
    filenames = ['*.ttl']
    mimetypes = ['text/x-teratermmacro']
    version_added = '2.4'

    tokens = {
        'root': [
            include('comments'),
            include('labels'),
            include('commands'),
            include('builtin-variables'),
            include('user-variables'),
            include('operators'),
            include('numeric-literals'),
            include('string-literals'),
            include('all-whitespace'),
            (r'\S', Text),
        ],
        'comments': [
            (r';[^\r\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'in-comment'),
        ],
        'in-comment': [
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[^*/]+', Comment.Multiline),
            (r'[*/]', Comment.Multiline)
        ],
        'labels': [
            (r'(?i)^(\s*)(:[a-z0-9_]+)', bygroups(Text.Whitespace, Name.Label)),
        ],
        'commands': [
            (words((
                'basename', 'beep', 'bplusrecv', 'bplussend', 'break',
                'bringupbox',
                # 'call' is handled separately.
                'callmenu', 'changedir', 'checksum16', 'checksum16file',
                'checksum32', 'checksum32file', 'checksum8', 'checksum8file',
                'clearscreen', 'clipb2var', 'closesbox', 'closett', 'code2str',
                'connect', 'continue', 'crc16', 'crc16file', 'crc32',
                'crc32file', 'cygconnect', 'delpassword', 'delpassword2',
                'dirname', 'dirnamebox', 'disconnect', 'dispstr', 'do', 'else',
                'elseif', 'enablekeyb', 'end', 'endif', 'enduntil', 'endwhile',
                'exec', 'execcmnd', 'exit', 'expandenv', 'fileclose',
                'fileconcat', 'filecopy', 'filecreate', 'filedelete',
                'filelock', 'filemarkptr', 'filenamebox', 'fileopen',
                'fileread', 'filereadln', 'filerename', 'filesearch',
                'fileseek', 'fileseekback', 'filestat', 'filestrseek',
                'filestrseek2', 'filetruncate', 'fileunlock', 'filewrite',
                'filewriteln', 'findclose', 'findfirst', 'findnext',
                'flushrecv', 'foldercreate', 'folderdelete', 'foldersearch',
                'for', 'getdate', 'getdir', 'getenv', 'getfileattr',
                'gethostname', 'getipv4addr', 'getipv6addr', 'getmodemstatus',
                'getpassword', 'getpassword2', 'getspecialfolder', 'gettime',
                'gettitle', 'getttdir', 'getttpos', 'getver',
                # 'goto' is handled separately.
                'if', 'ifdefined', 'include', 'inputbox', 'int2str', 'intdim',
                'ispassword', 'ispassword2', 'kmtfinish', 'kmtget', 'kmtrecv',
                'kmtsend', 'listbox', 'loadkeymap', 'logautoclosemode',
                'logclose', 'loginfo', 'logopen', 'logpause', 'logrotate',
                'logstart', 'logwrite', 'loop', 'makepath', 'messagebox',
                'mpause', 'next', 'passwordbox', 'pause', 'quickvanrecv',
                'quickvansend', 'random', 'recvfile', 'recvln', 'regexoption',
                'restoresetup', 'return', 'rotateleft', 'rotateright',
                'scprecv', 'scpsend', 'send', 'sendbinary', 'sendbreak',
                'sendbroadcast', 'sendfile', 'sendkcode', 'sendln',
                'sendlnbroadcast', 'sendlnmulticast', 'sendmulticast',
                'sendtext', 'setbaud', 'setdate', 'setdebug', 'setdir',
                'setdlgpos', 'setdtr', 'setecho', 'setenv', 'setexitcode',
                'setfileattr', 'setflowctrl', 'setmulticastname',
                'setpassword', 'setpassword2', 'setrts', 'setserialdelaychar',
                'setserialdelayline', 'setspeed', 'setsync', 'settime',
                'settitle', 'show', 'showtt', 'sprintf', 'sprintf2',
                'statusbox', 'str2code', 'str2int', 'strcompare', 'strconcat',
                'strcopy', 'strdim', 'strinsert', 'strjoin', 'strlen',
                'strmatch', 'strremove', 'strreplace', 'strscan', 'strspecial',
                'strsplit', 'strtrim', 'testlink', 'then', 'tolower',
                'toupper', 'unlink', 'until', 'uptime', 'var2clipb', 'wait',
                'wait4all', 'waitevent', 'waitln', 'waitn', 'waitrecv',
                'waitregex', 'while', 'xmodemrecv', 'xmodemsend', 'yesnobox',
                'ymodemrecv', 'ymodemsend', 'zmodemrecv', 'zmodemsend',
            ), prefix=r'(?i)\b', suffix=r'\b'),
             Keyword),
            (r'(?i)(call|goto)([ \t]+)([a-z0-9_]+)',
             bygroups(Keyword, Text.Whitespace, Name.Label)),
        ],
        'builtin-variables': [
            (words((
                'groupmatchstr1', 'groupmatchstr2', 'groupmatchstr3',
                'groupmatchstr4', 'groupmatchstr5', 'groupmatchstr6',
                'groupmatchstr7', 'groupmatchstr8', 'groupmatchstr9',
                'inputstr', 'matchstr', 'mtimeout', 'param1', 'param2',
                'param3', 'param4', 'param5', 'param6', 'param7', 'param8',
                'param9', 'paramcnt', 'params', 'result', 'timeout',
            ), prefix=r'(?i)', suffix=r'\b'),
             Name.Builtin),
        ],
        'user-variables': [
            (r'(?i)[a-z_][a-z0-9_]*', Name.Variable),
        ],
        'numeric-literals': [
            (r'(-?)([0-9]+)', bygroups(Operator, Number.Integer)),
            (r'(?i)\$[0-9a-f]+', Number.Hex),
        ],
        'string-literals': [
            (r'(?i)#(?:[0-9]+|\$[0-9a-f]+)', String.Char),
            (r"'[^'\n]*'", String.Single),
            (r'"[^"\n]*"', String.Double),
            # Opening quotes without a closing quote on the same line are errors.
            (r"('[^']*)(\n)", bygroups(Error, Text.Whitespace)),
            (r'("[^"]*)(\n)', bygroups(Error, Text.Whitespace)),
        ],
        'operators': [
            (r'and|not|or|xor', Operator.Word),
            (r'[!%&*+<=>^~\|/-]+', Operator),
            (r'[()]', String.Symbol),
        ],
        'all-whitespace': [
            (r'\s+', Text.Whitespace),
        ],
    }

    # Turtle and Tera Term macro files share the same file extension
    # but each has a recognizable and distinct syntax.
    def analyse_text(text):
        if re.search(TeraTermLexer.tokens['commands'][0][0], text):
            return 0.01
