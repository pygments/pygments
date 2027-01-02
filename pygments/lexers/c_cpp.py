"""
    pygments.lexers.c_cpp
    ~~~~~~~~~~~~~~~~~~~~~

    Lexers for C/C++ languages.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re

from pygments.lexer import RegexLexer, include, bygroups, using, \
    this, inherit, default, words
from pygments.util import get_bool_opt
from pygments.token import Text, Comment, Operator, Keyword, Name, String, \
    Number, Punctuation, Whitespace

__all__ = ['CLexer', 'CppLexer']


class CFamilyLexer(RegexLexer):
    """
    For C family source code.  This is used as a base class to avoid repetitious
    definitions.
    """

    # The trailing ?, rather than *, avoids a geometric performance drop here.
    #: only one /* */ style comment
    _ws1 = r'\s*(?:/[*].*?[*]/\s*)?'
    #: the same on one line, so that a run of blank lines is not scanned
    #: again from each of its lines
    _ws_line = r'[^\S\n]*(?:/[*].*?[*]/[^\S\n]*)?'

    # Hexadecimal part in an hexadecimal integer/floating-point literal.
    # This includes decimal separators matching.
    _hexpart = r'[0-9a-fA-F](\'?[0-9a-fA-F])*'
    # Decimal part in an decimal integer/floating-point literal.
    # This includes decimal separators matching.
    _decpart = r'\d(\'?\d)*'
    # Integer literal suffix (e.g. 'ull' or 'll').
    _intsuffix = r'(([uU][zZ])|([zZ][uU]?)|([uU][lL]{0,2})|([lL]{1,2}[uU]?))?'
    # Floating-point literal suffix, with the extended floating-point
    # suffixes of C++23 (e.g. 'f16' or 'bf16').
    _floatsuffix = r'(?:[fF](?:16|32|64|128)|bf16|BF16|[fFlL])?'

    # Identifier regex with C and C++ Universal Character Name (UCN) support.
    _ident = r'(?!\d)(?:[\w$]|\\u[0-9a-fA-F]{4}|\\U[0-9a-fA-F]{8})+'
    _namespaced_ident = r'(?!\d)(?:[\w$]|\\u[0-9a-fA-F]{4}|\\U[0-9a-fA-F]{8}|::)+'

    # Single and multiline comment regexes
    # Beware not to use *? for the inner content! When these regexes
    # are embedded in larger regexes, that can cause the stuff*? to
    # match more than it would have if the regex had been used in
    # a standalone way ...
    _comment_single = r'//(?:\\[^\S\n]*\n|[^\n])*\n'
    _comment_multiline = r'/(?:\\\n)?[*](?:[^*]|[*](?!(?:\\\n)?/))*[*](?:\\\n)?/'

    # Regex to match optional comments
    _possible_comments = rf'\s*(?:(?:(?:{_comment_single})|(?:{_comment_multiline}))\s*)*'
    # The same, after a group that has taken all of the blanks already: the
    # blanks can then be divided between the two in only one way.
    _comments_after_blanks = rf'(?:(?:(?:{_comment_single})|(?:{_comment_multiline}))\s*)*'

    # Skip complete comments so their ')' cannot end the parameter list.
    # Even when backtracking, a comment opener cannot be division and
    # a // comment cannot end at an escaped newline.
    _signature = (r'\((?!\s*[-+]?\.?\d)(?:[^;/"\')]|/(?!/|(?:\\\n)?[*])|'
                  rf'{_comment_single}(?<!\\\n)|{_comment_multiline})*\)')

    tokens = {
        'whitespace': [
            # preprocessor directives: without whitespace
            (r'^#if\s+0', Comment.Preproc, 'if0'),
            ('^#', Comment.Preproc, 'macro'),
            # or with whitespace
            ('^(' + _ws_line + r')(#if\s+0)',
             bygroups(using(this), Comment.Preproc), 'if0'),
            ('^(' + _ws_line + ')(#)',
             bygroups(using(this), Comment.Preproc), 'macro'),
            # Labels:
            # Line start and possible indentation.
            (r'(^[ \t]*)'
             # Not followed by keywords which can be mistaken as labels.
             r'(?!(?:public|private|protected|default)\b)'
             # Actual label, followed by a single colon.
             r'(' + _ident + r')(\s*)(:)(?!:)',
             bygroups(Whitespace, Name.Label, Whitespace, Punctuation)),
            (r'\n', Whitespace),
            (r'[^\S\n]+', Whitespace),
            (r'\\[^\S\n]*\n', Text),  # line continuation
            (_comment_single, Comment.Single),
            (_comment_multiline, Comment.Multiline),
            # Open until EOF, so no ending delimiter
            (r'/(\\\n)?[*][\w\W]*', Comment.Multiline),
        ],
        'statements': [
            include('keywords'),
            include('types'),
            (r'([LuU]|u8)?(")', bygroups(String.Affix, String), 'string'),
            # Every character or escape can be matched in one way only, and a
            # quote after a backslash does not start a literal that would run
            # over all the escaped quotes after it, so that a literal without
            # its closing quote fails in linear time.
            (r"(?<!\\)([LuU]|u8)?(')((?:\\.|[^\\\'\n])+)(')",
             bygroups(String.Affix, String.Char, String.Char, String.Char)),

             # Hexadecimal floating-point literals (C11, C++17)
            (r'0[xX](' + _hexpart + r'\.(' + _hexpart + r')?|\.' + _hexpart +
             r'|' + _hexpart + r')[pP][+-]?' + _hexpart + r'[lL]?', Number.Float),

            (r'(' + _decpart + r'\.' + _decpart + r'|\.' + _decpart + r'|' +
             _decpart + r')[eE][+-]?' + _decpart + _floatsuffix, Number.Float),
            (r'((' + _decpart + r'\.(' + _decpart + r')?|\.' +
             _decpart + r')' + _floatsuffix + r')|(' + _decpart + r'[fF])', Number.Float),
            (r'0[xX]' + _hexpart + _intsuffix, Number.Hex),
            (r'0[bB][01](\'?[01])*' + _intsuffix, Number.Bin),
            (r'0(\'?[0-7])+' + _intsuffix, Number.Oct),
            (_decpart + _intsuffix, Number.Integer),
            (r'[~!%^&*+=|?:<>/-]', Operator),
            (r'[()\[\],.]', Punctuation),
            (r'(true|false|NULL|nullptr)\b', Name.Builtin),
            (_ident, Name)
        ],
        'types': [
            (words(('int8', 'int16', 'int32', 'int64', 'wchar_t'), prefix=r'__',
                    suffix=r'\b'), Keyword.Reserved),
            (words(('bool', 'int', 'long', 'float', 'short', 'double', 'char',
                    'unsigned', 'signed', 'void', '_BitInt',
                    '__int128'), suffix=r'\b'), Keyword.Type)
        ],
        'keywords': [
            (r'(struct|union)(\s+)', bygroups(Keyword, Whitespace), 'classname'),
            (r'case\b', Keyword, 'case-value'),
            (words(('asm', 'auto', 'break', 'const', 'constexpr', 'continue', 'countof', 'default',
                    'defer', 'do', 'else', 'enum', 'extern', 'for', 'goto', 'if', 'register', 
                    'restricted', 'return', 'sizeof', 'struct', 'static', 'switch', 
                    'typedef', 'typeof', 'typeof_unqual', 'volatile', 'while', 'union',
                    'thread_local', 'alignas', 'alignof', 'static_assert', '_Pragma', 'fortran'),
                   suffix=r'\b'), Keyword),
            (words(('inline', '_inline', '__inline', 'naked', 'restrict',
                    'thread'), suffix=r'\b'), Keyword.Reserved),
            # Vector intrinsics
            (r'(__m(128i|128d|128|64))\b', Keyword.Reserved),
            # Microsoft-isms
            (words((
                'asm', 'based', 'except', 'stdcall', 'cdecl',
                'fastcall', 'declspec', 'finally', 'try',
                'leave', 'w64', 'unaligned', 'raise', 'noop',
                'identifier', 'forceinline', 'assume', 'null'),
                prefix=r'__', suffix=r'\b'), Keyword.Reserved)
        ],
        'root': [
            include('whitespace'),
            # Functions with an 'auto' return type. These must come before
            # 'keywords', which would otherwise match 'auto' first. Without a
            # body or a trailing return type, `auto name(...)` is a variable,
            # as in `auto lock(mutex);`.
            (r'(auto)(\s*[&*]+\s*|\s+)(' + _namespaced_ident +
             r')(\([^;"\')]*?\))([^;{/"\']*)(\{)',
             bygroups(Keyword, using(this), Name.Function, using(this),
                      using(this), Punctuation),
             'function'),
            (r'(auto)(\s*[&*]+\s*|\s+)(' + _namespaced_ident +
             r')(\([^;"\')]*?\))'
             r'([^;{/"\'-]*(?:-(?!>)[^;{/"\'-]*)*->[^;/"\']*)(;)',
             bygroups(Keyword, using(this), Name.Function, using(this),
                      using(this), Punctuation)),
            include('keywords'),
            # functions
            (r'(' + _namespaced_ident + r'(?:[&*\s])+)'  # return arguments
             r'(' + _comments_after_blanks + r')'
             r'(' + _namespaced_ident + r')'             # method name
             r'(' + _possible_comments + r')'
             r'(' + _signature + r')'
             r'(' + _possible_comments + r')'
             r'([^;{/"\']*)(\{)',
             bygroups(using(this), using(this, state='whitespace'),
                      Name.Function, using(this, state='whitespace'),
                      using(this), using(this, state='whitespace'),
                      using(this), Punctuation),
             'function'),
            # function declarations
            (r'(' + _namespaced_ident + r'(?:[&*\s])+)'  # return arguments
             r'(' + _comments_after_blanks + r')'
             r'(' + _namespaced_ident + r')'             # method name
             r'(' + _possible_comments + r')'
             r'(' + _signature + r')'
             r'(' + _possible_comments + r')'
             r'([^;/"\']*)(;)',
             bygroups(using(this), using(this, state='whitespace'),
                      Name.Function, using(this, state='whitespace'),
                      using(this), using(this, state='whitespace'),
                      using(this), Punctuation)),
            include('types'),
            default('statement'),
        ],
        'statement': [
            include('whitespace'),
            include('statements'),
            (r'\}', Punctuation),
            (r'[{;]', Punctuation, '#pop'),
        ],
        'function': [
            include('whitespace'),
            include('statements'),
            (';', Punctuation),
            (r'\{', Punctuation, '#push'),
            (r'\}', Punctuation, '#pop'),
        ],
        'string': [
            (r'"', String, '#pop'),
            (r'\\([\\abfnrtv"\']|x[a-fA-F0-9]{2,4}|'
             r'u[a-fA-F0-9]{4}|U[a-fA-F0-9]{8}|[0-7]{1,3})', String.Escape),
            (r'[^\\"\n]+', String),  # all other characters
            (r'\\\n', String),  # line continuation
            (r'\\', String),  # stray backslash
        ],
        'macro': [
            (r'('+_ws1+r')(include)('+_ws1+r')("[^"]+"|<[^>]+>)([^\S\n]*)([^/\n]*/[*][\s\S]*?[*]/)',
                bygroups(using(this), Comment.Preproc, using(this),
                         Comment.PreprocFile, using(this), Comment.Multiline)),
            (r'('+_ws1+r')(include)('+_ws1+r')("[^"]+"|<[^>]+>)([^\S\n]*)([^\n]*)',
                bygroups(using(this), Comment.Preproc, using(this),
                         Comment.PreprocFile, using(this), Comment.Single)),
            # a backslash that does not start a line continuation
            (r'(?:[^/\\\n]|\\(?![^\S\n]*\n))+', Comment.Preproc),
            (r'/[*][\s\S]*?(?:[*]/|\Z)', Comment.Multiline),
            (r'//[^\n]*\n', Comment.Single, '#pop'),
            (r'/', Comment.Preproc),
            (r'\\[^\S\n]*\n', Comment.Preproc),
            (r'\n', Whitespace, '#pop'),
        ],
        'if0': [
            (r'^\s*#if.*?(?<!\\)\n', Comment.Preproc, '#push'),
            (r'^\s*#el(?:se|if).*\n', Comment.Preproc, '#pop'),
            (r'^\s*#endif.*?(?<!\\)\n', Comment.Preproc, '#pop'),
            (r'[^\n]*\n', Comment),
        ],
        'classname': [
            include('whitespace'),
            # C/C++ attributes before type name
            (r'\[\[(?=[^\[\]]*\]\])', Punctuation, 'attribute'),
            include('class-specifiers'),
            (_ident, Name.Class, '#pop'),
            # template specification
            (r'\s*(?=>)', Text, '#pop'),
            default('#pop')
        ],
        # Specifiers between the keyword and the type name, as in
        # ``struct alignas(16) Foo``.
        'class-specifiers': [
            (r'(alignas)(\s*)(\()',
             bygroups(Keyword, Whitespace, Punctuation), 'specifier-args'),
            (r'(__declspec)(\s*)(\()',
             bygroups(Keyword.Reserved, Whitespace, Punctuation), 'specifier-args'),
            (r'(__attribute__)(\s*)(\()',
             bygroups(Name, Whitespace, Punctuation), 'specifier-args'),
        ],
        'specifier-args': [
            (r'\)', Punctuation, '#pop'),
            (r'\(', Punctuation, '#push'),
            (r'[{};]', Punctuation),
            include('whitespace'),
            include('statements'),
        ],
        # Mark identifiers preceded by `case` keyword as constants.
        'case-value': [
            (r'(?<!:)(:)(?!:)', Punctuation, '#pop'),
            (_ident, Name.Constant),
            include('whitespace'),
            include('statements'),
        ],
        'attribute': [
            (r'\]\]', Punctuation, '#pop'),
            (_ident, Name.Attribute),
            (r'\(', Punctuation, 'attribute-args'),
            (r'::', Punctuation),
            (r',', Punctuation),
            include('whitespace'),
        ],
        'attribute-args': [
            (r'\)', Punctuation, '#pop'),
            (r'\(', Punctuation, '#push'),
            include('statements'),
        ],
    }

    stdlib_types = {
        'size_t', 'ssize_t', 'off_t', 'wchar_t', 'ptrdiff_t', 'sig_atomic_t', 'fpos_t',
        'clock_t', 'time_t', 'va_list', 'jmp_buf', 'FILE', 'DIR', 'div_t', 'ldiv_t',
        'mbstate_t', 'wctrans_t', 'wint_t', 'wctype_t', 'byte'}
    c99_types = {
        'int8_t', 'int16_t', 'int32_t', 'int64_t', 'uint8_t',
        'uint16_t', 'uint32_t', 'uint64_t', 'int_least8_t', 'int_least16_t',
        'int_least32_t', 'int_least64_t', 'uint_least8_t', 'uint_least16_t',
        'uint_least32_t', 'uint_least64_t', 'int_fast8_t', 'int_fast16_t', 'int_fast32_t',
        'int_fast64_t', 'uint_fast8_t', 'uint_fast16_t', 'uint_fast32_t', 'uint_fast64_t',
        'intptr_t', 'uintptr_t', 'intmax_t', 'uintmax_t'}
    linux_types = {
        'clockid_t', 'cpu_set_t', 'cpumask_t', 'dev_t', 'gid_t', 'id_t', 'ino_t', 'key_t',
        'mode_t', 'nfds_t', 'pid_t', 'rlim_t', 'sig_t', 'sighandler_t', 'siginfo_t',
        'sigset_t', 'sigval_t', 'socklen_t', 'timer_t', 'uid_t'}
    c11_atomic_types = {
        'atomic_bool', 'atomic_char', 'atomic_schar', 'atomic_uchar', 'atomic_short',
        'atomic_ushort', 'atomic_int', 'atomic_uint', 'atomic_long', 'atomic_ulong',
        'atomic_llong', 'atomic_ullong', 'atomic_char16_t', 'atomic_char32_t', 'atomic_wchar_t',
        'atomic_int_least8_t', 'atomic_uint_least8_t', 'atomic_int_least16_t',
        'atomic_uint_least16_t', 'atomic_int_least32_t', 'atomic_uint_least32_t',
        'atomic_int_least64_t', 'atomic_uint_least64_t', 'atomic_int_fast8_t',
        'atomic_uint_fast8_t', 'atomic_int_fast16_t', 'atomic_uint_fast16_t',
        'atomic_int_fast32_t', 'atomic_uint_fast32_t', 'atomic_int_fast64_t',
        'atomic_uint_fast64_t', 'atomic_intptr_t', 'atomic_uintptr_t', 'atomic_size_t',
        'atomic_ptrdiff_t', 'atomic_intmax_t', 'atomic_uintmax_t'}

    def __init__(self, **options):
        self.stdlibhighlighting = get_bool_opt(options, 'stdlibhighlighting', True)
        self.c99highlighting = get_bool_opt(options, 'c99highlighting', True)
        self.c11highlighting = get_bool_opt(options, 'c11highlighting', True)
        self.platformhighlighting = get_bool_opt(options, 'platformhighlighting', True)
        # Precompute the union of enabled type sets so that each Name token
        # only needs a single set membership test at tokenization time.
        highlighted_types = set()
        if self.stdlibhighlighting:
            highlighted_types |= self.stdlib_types
        if self.c99highlighting:
            highlighted_types |= self.c99_types
        if self.c11highlighting:
            highlighted_types |= self.c11_atomic_types
        if self.platformhighlighting:
            highlighted_types |= self.linux_types
        self._highlighted_types = highlighted_types
        RegexLexer.__init__(self, **options)

    def get_tokens_unprocessed(self, text, stack=('root',)):
        highlighted_types = self._highlighted_types
        for index, token, value in \
                RegexLexer.get_tokens_unprocessed(self, text, stack):
            if token is Name and value in highlighted_types:
                token = Keyword.Type
            yield index, token, value


class CLexer(CFamilyLexer):
    """
    For C source code with preprocessor directives.

    Additional options accepted:

    `stdlibhighlighting`
        Highlight common types found in the C/C++ standard library (e.g. `size_t`).
        (default: ``True``).

    `c99highlighting`
        Highlight common types found in the C99 standard library (e.g. `int8_t`).
        Actually, this includes all fixed-width integer types.
        (default: ``True``).

    `c11highlighting`
        Highlight atomic types found in the C11 standard library (e.g. `atomic_bool`).
        (default: ``True``).

    `platformhighlighting`
        Highlight common types found in the platform SDK headers (e.g. `clockid_t` on Linux).
        (default: ``True``).
    """
    name = 'C'
    aliases = ['c']
    filenames = ['*.c', '*.h', '*.idc', '*.x[bp]m']
    mimetypes = ['text/x-chdr', 'text/x-csrc', 'image/x-xbitmap', 'image/x-xpixmap']
    url = 'https://en.wikipedia.org/wiki/C_(programming_language)'
    version_added = ''
    priority = 0.1

    tokens = {
        'statements': [
            # C23 attributes [[...]] — lookahead to avoid matching ObjC's [[obj msg] msg]
            (r'\[\[(?=[^\[\]]*\]\])', Punctuation, 'attribute'),
            inherit,
        ],
        'keywords': [
            (words((
                '_Alignas', '_Alignof', '_Noreturn', '_Countof', '_Generic', '_Thread_local',
                '_Static_assert', '_Imaginary', 'noreturn', 'imaginary', 'complex'),
                suffix=r'\b'), Keyword),
            inherit
        ],
        'types': [
            (words(('_Bool', '_Complex', '_Atomic', '_Decimal32', '_Decimal64', '_Decimal128'), suffix=r'\b'), Keyword.Type),
            inherit
        ]
    }

    def analyse_text(text):
        if re.search(r'^[^\S\n]*#include [<"]', text, re.MULTILINE):
            return 0.1
        if re.search(r'^[^\S\n]*#ifn?def ', text, re.MULTILINE):
            return 0.1


class CppLexer(CFamilyLexer):
    """
    For C++ source code with preprocessor directives.

    Additional options accepted:

    `stdlibhighlighting`
        Highlight common types found in the C/C++ standard library (e.g. `size_t`).
        (default: ``True``).

    `c99highlighting`
        Highlight common types found in the C99 standard library (e.g. `int8_t`).
        Actually, this includes all fixed-width integer types.
        (default: ``True``).

    `c11highlighting`
        Highlight atomic types found in the C11 standard library (e.g. `atomic_bool`).
        (default: ``True``).

    `platformhighlighting`
        Highlight common types found in the platform SDK headers (e.g. `clockid_t` on Linux).
        (default: ``True``).
    """
    name = 'C++'
    url = 'https://isocpp.org/'
    aliases = ['cpp', 'c++']
    filenames = ['*.cpp', '*.hpp', '*.c++', '*.h++',
                 '*.cc', '*.hh', '*.cxx', '*.hxx',
                 '*.C', '*.H', '*.cp', '*.CPP', '*.tpp',
                 '*.cppm', '*.ixx', '*.mxx', '*.ipp']
    mimetypes = ['text/x-c++hdr', 'text/x-c++src']
    version_added = ''
    priority = 0.1

    # Constructors and destructors have no return type, so the function rules
    # of C do not see them.  The name can be qualified (``A::A``, ``A::~A``),
    # and it is not a keyword that has a parenthesis after it, also one of the
    # languages that build on this one, such as ``lambda`` in Pike.
    _ctor_name = (
        r'(?!(?:alignas|alignof|asm|catch|co_await|co_return|co_yield|decltype'
        r'|delete|for|foreach|gauge|if|lambda|new|noexcept|operator|requires'
        r'|return|sizeof|static_assert|switch|throw|typeid|while)\b)'
        rf'(?:{CFamilyLexer._ident}\s*::\s*)*~?{CFamilyLexer._ident}')
    # A parameter list that stops at a ``{`` or ``;``, so that an attempt that
    # fails does not scan the rest of the text.
    _ctor_signature = (
        r'\((?:[^;{}/"\')]|/(?!/|(?:\\\n)?[*])|'
        rf'{CFamilyLexer._comment_single}(?<!\\\n)|'
        rf'{CFamilyLexer._comment_multiline})*\)')

    tokens = {
        'statement': [
            (r'\}', Punctuation, '#pop'),
            inherit,
        ],
        'statements': [
            # C++11 raw strings
            (r'((?:[LuU]|u8)?R)(")([^\\()\s]{,16})(\()([\s\S]*?)(\)\3)(")',
             bygroups(String.Affix, String, String.Delimiter, String.Delimiter,
                      String, String.Delimiter, String)),
            # C++26 annotations [[=Annotation]]
            (r'(\[\[)(=)(' + CFamilyLexer._ident + r')',
             bygroups(Punctuation, Punctuation, Name.Decorator), 'annotation'),
            # C++11 attributes [[...]]
            (r'\[\[(?=[^\[\]]*\]\])', Punctuation, 'attribute'),
            (CFamilyLexer._ident + r'(?=\s*::)', Name.Namespace.Ref),
            inherit,
        ],
        'root': [
            (r'(public|protected|private)(' + CFamilyLexer._possible_comments + r')(:)(?!:)',
             bygroups(Keyword, using(this, state='whitespace'), Operator)),
            # C++26 annotations and C++11 attributes before a declaration
            (r'(\[\[)(=)(' + CFamilyLexer._ident + r')',
             bygroups(Punctuation, Punctuation, Name.Decorator), 'annotation'),
            (r'\[\[(?=[^\[\]]*\]\])', Punctuation, 'attribute'),
            # A constructor or destructor with a body, after the optional
            # ``noexcept`` and the initializer list of a constructor.  The two
            # are lexed apart, as ``noexcept :`` at the start of a text looks
            # like a label.
            (rf'({_ctor_name})({CFamilyLexer._possible_comments})'
             rf'({_ctor_signature})'
             rf'(\s*noexcept\b(?:\s*\([^;{{}}()]*\))?)?'
             rf'(\s*:(?!:)[^;{{/"\']*)?(\s*)(\{{)',
             bygroups(Name.Function, using(this, state='whitespace'),
                      using(this), using(this, state='statement'),
                      using(this, state='statement'),
                      using(this, state='whitespace'), Punctuation),
             'function'),
            # ``= default;`` and ``= delete;``
            (rf'({_ctor_name})({CFamilyLexer._possible_comments})'
             rf'({_ctor_signature})(?=\s*=\s*(?:default|delete)\s*;)',
             bygroups(Name.Function, using(this, state='whitespace'),
                      using(this))),
            # The declaration of a destructor, which is not a call of a macro
            # because of the ``~``.
            (rf'((?:{CFamilyLexer._ident}\s*::\s*)*~{CFamilyLexer._ident})'
             rf'({CFamilyLexer._possible_comments})({_ctor_signature})'
             r'(?=\s*(?:noexcept\b[^;{}]*)?;)',
             bygroups(Name.Function, using(this, state='whitespace'),
                      using(this))),
            inherit,
            # C++ Microsoft-isms
            (words(('virtual_inheritance', 'uuidof', 'super', 'extends', 'single_inheritance',
                    'multiple_inheritance', 'interface', 'implements', 'event', 'finally', 'null'),
                   prefix=r'__', suffix=r'\b'), Keyword.Reserved),
            # Offload C++ extensions, http://offload.codeplay.com/
            (r'__(offload|blockingoffload|outer)\b', Keyword.Pseudo),
        ],
        'classname': [
            include('whitespace'),
            # C++26 annotations before type name
            (r'(\[\[)(=)(' + CFamilyLexer._ident + r')',
             bygroups(Punctuation, Punctuation, Name.Decorator), 'annotation'),
            # C++ attributes before type name
            (r'\[\[(?=[^\[\]]*\]\])', Punctuation, 'attribute'),
            include('class-specifiers'),
            (CFamilyLexer._ident, Name.Class, '#pop'),
            # template specification
            (r'\s*(?=>)', Text, '#pop'),
            default('#pop')
        ],
        'enumname': [
            include('whitespace'),
            # 'enum class' and 'enum struct' C++11 support
            (words(('class', 'struct'), suffix=r'\b'), Keyword),
            # C++26 annotations before enum name
            (r'(\[\[)(=)(' + CFamilyLexer._ident + r')',
             bygroups(Punctuation, Punctuation, Name.Decorator), 'annotation'),
            # C++ attributes before enum name
            (r'\[\[(?=[^\[\]]*\]\])', Punctuation, 'attribute'),
            include('class-specifiers'),
            (CFamilyLexer._ident, Name.Class, '#pop'),
            # template specification
            (r'\s*(?=>)', Text, '#pop'),
            default('#pop')
        ],
        'attribute': [
            (r'using\b', Keyword),
            (r':', Punctuation),
            inherit,
        ],
        'keywords': [
            (r'(class|concept|typename)(\s+)', bygroups(Keyword, Whitespace), 'classname'),
            (r'using(?=\s+(?:namespace\s+)?' + CFamilyLexer._ident + r'\s*::)',
             Keyword, 'using-path'),
            (words((
                'catch', 'const_cast', 'delete', 'dynamic_cast', 'explicit',
                'export', 'friend', 'mutable', 'new', 'operator',
                'private', 'protected', 'public', 'reinterpret_cast', 'class',
                '__restrict', 'static_cast', 'template', 'this', 'throw', 'throws',
                'try', 'typeid', 'using', 'virtual', 'concept',
                'decltype', 'noexcept', 'override', 'final', 'constinit', 'consteval',
                'co_await', 'co_return', 'co_yield', 'requires', 'import', 'module',
                'typename', 'and', 'and_eq', 'bitand', 'bitor', 'compl', 'not',
                'not_eq', 'or', 'or_eq', 'xor', 'xor_eq', 'contract_assert', 'pre', 'post'),
               suffix=r'\b'), Keyword),
            (r'namespace\b', Keyword, 'namespace'),
            (r'(enum)(\s+)', bygroups(Keyword, Whitespace), 'enumname'),
            inherit
        ],
        'types': [
            (r'char(16_t|32_t|8_t)\b', Keyword.Type),
            inherit
        ],
        'namespace': [
            (r';', Punctuation, ('#pop', 'root')),
            (r'\{', Punctuation, ('#pop', 'namespace-body')),
            (r'inline\b', Keyword.Reserved),
            (CFamilyLexer._ident, Name.Namespace),
            include('statement')
        ],
        'using-path': [
            include('whitespace'),
            (r'namespace\b', Keyword),
            (CFamilyLexer._ident, Name.Namespace),
            (r'::', Punctuation),
            (r';', Punctuation, '#pop'),
            default('#pop'),
        ],
        'namespace-body': [
            (r'\}', Punctuation, '#pop'),
            include('root'),
        ],
        'annotation': [
            (r'\]\]', Punctuation, '#pop'),
            (r'\(', Punctuation, 'annotation-args'),
            (r'::', Punctuation),
            (r',', Punctuation),
            (CFamilyLexer._ident, Name.Decorator),
            include('whitespace'),
        ],
        'annotation-args': [
            (r'\)', Punctuation, '#pop'),
            (r'\(', Punctuation, '#push'),
            include('statements'),
        ],
    }

    def analyse_text(text):
        if re.search('#include <[a-z_]+>', text):
            return 0.2
        if re.search('using namespace ', text):
            return 0.4
