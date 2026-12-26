"""
Pygments lexer for the With programming language.
"""
import re

from pygments.lexer import RegexLexer, include
from pygments.token import (
    Text, Comment, Keyword, Name, String, Number,
    Operator, Punctuation, Error,
)

__all__ = ['WithLexer']

# Always-reserved words (Token.with tag_from_keyword; 45 with true/false/null).
_KEYWORDS = frozenset("""
fn let var if else match for in while loop return break continue with as mut
type trait impl use pub async await unsafe comptime yield defer extern select
not and or const it errdefer move enum asm goto copy do no_suspend
""".split())
_CONSTANTS = frozenset(('true', 'false', 'null'))
# §29.11 (D235): keywords only where their construct can begin.
_CONTEXTUAL = frozenset("""
extend dyn module gen c_import ephemeral where opaque union global
error implicit
""".split())
# WCL header words (§31, D202/D263).
_WCL = frozenset(('contract', 'convention', 'facts'))
_BUILTIN_TYPES = frozenset("""
i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 bool str usize isize
Unit Never CStr Self Option Result List HashMap HashSet BTreeMap BTreeSet
Box Rc Arc Mutex Atomic Task Channel Sender Receiver
Int UInt String StrView CString FixedString Range Regex Duration Instant
Gen Materialized SlotMap Handle
c_char c_short c_ushort c_int c_uint c_long c_ulong c_longlong
c_ulonglong c_longdouble c_void c_va_list
""".split())
# Prelude constructors of Option/Result: identifiers, not keywords.
_BUILTIN_CONSTANTS = frozenset(('None', 'Some', 'Ok', 'Err', 'newaxis'))

# Numeric type suffixes (Lexer.with numeric_suffix_len; the §30 appendix
# omits i128/u128 but the normative lexer accepts them). A suffix is only
# taken when no further identifier character follows (suffix_accept).
_SUFFIX = r'(?:[iu](?:8|16|32|64|128)|usize|isize|f(?:32|64))(?![A-Za-z0-9_])'
_FSUFFIX = r'f(?:32|64)(?![A-Za-z0-9_])'

_ESCAPES = [
    (r'\\u\{[0-9a-fA-F]{1,6}\}', String.Escape),   # §29.7
    (r'\\x[0-9a-fA-F]{2}', String.Escape),
    (r'\\.', String.Escape),
]


def _ident_action(lexer, match):
    """Classify a word: keyword, constant, contextual word, builtin, name."""
    word = match.group()
    if word in _KEYWORDS:
        tok = Keyword
    elif word in _CONSTANTS:
        tok = Keyword.Constant
    elif word in _CONTEXTUAL or word in _WCL:
        tok = Keyword          # contextual words are judged in the post-pass
    elif word in _BUILTIN_TYPES or word in _BUILTIN_CONSTANTS:
        tok = Name.Builtin
    elif word == 'self':
        tok = Name.Builtin.Pseudo
    else:
        tok = Name
    yield match.start(), tok, word


_ROOT = [
    (r'\A#![^\n]*', Comment.Hashbang),             # lexer_shebang_len: byte 0 only
    (r'//[!/][^\n]*', Comment.Special),
    (r'//[^\n]*', Comment.Single),
    (r'\s+', Text),
    # Operators: the exact Token.with set. No ::, &&, ||, ..< or ~=.
    (r'\+\+=|\+\+|\+%=|\+%|\+\|=|\+\||\+=', Operator),
    (r'->|-%=|-%|-\|=|-\||-=', Operator),
    (r'\*%=|\*%|\*\|=|\*\||\*=', Operator),
    (r'%=', Operator),
    (r'==|=~|=>|=', Operator),
    (r'!=|!~|!', Operator),
    (r'\?\.|\?\?|\?', Operator),
    (r'<<=|<<|<\||<=|<', Operator),
    (r'>>=|>>|>=|>', Operator),
    (r'\|>|\|=|\|', Operator),
    (r'\^=|\^', Operator),
    (r'&=|&', Operator),
    (r'\.\.\.|\.\.=|\.\.|\.=', Operator),
    (r'[~@+\-*/%]', Operator),
    (r'/=?', Operator),   # fallback; code-context '/' is handled by the slash hook
    (r'[{}()\[\],;:.]', Punctuation),
    # Strings. c"..." is a C-string (§15.3, D155); r"..." / r#"..."# are raw
    # with any number of hashes (lex_raw_string_end); f"..." interpolates.
    (r'"""', String, 'triple-string'),
    (r'r(#+)"[\s\S]*?"\1', String),
    (r'r#+"', String, 'raw-string-h'),
    (r'r"', String, 'raw-string-0'),
    (r'f"', String.Interpol, 'fstring'),
    (r'c"', String, 'string'),
    (r'"', String, 'string'),
    # Char/byte literals, then labels ('name, no closing quote).
    (r"b'(?:\\x[0-9a-fA-F]{2}|\\.|[^'\\\n])'", String.Char),
    (r"'(?:\\x[0-9a-fA-F]{2}|\\.|[^'\\\n])'", String.Char),
    (r"'[a-zA-Z_][a-zA-Z0-9_]*", Name.Label),
    # Regex capture references ($0, $1, $name — §15.8).
    (r'\$[a-zA-Z0-9_]+', Name.Variable),
    # Numbers (lex_number): floats need a digit after '.', exponent-only
    # floats are allowed, suffixes apply to every base.
    (r'0[xX][0-9a-fA-F_]+(?:' + _SUFFIX + r')?', Number.Hex),
    (r'0[bB][01_]+' + _FSUFFIX, Number.Float),
    (r'0[bB][01_]+(?:' + _SUFFIX + r')?', Number.Bin),
    (r'0[oO][0-7_]+' + _FSUFFIX, Number.Float),
    (r'0[oO][0-7_]+(?:' + _SUFFIX + r')?', Number.Oct),
    (r'[0-9][0-9_]*\.[0-9][0-9_]*(?:[eE][+-]?[0-9][0-9_]*)?(?:' + _SUFFIX + r')?', Number.Float),
    (r'[0-9][0-9_]*[eE][+-]?[0-9][0-9_]*(?:' + _SUFFIX + r')?', Number.Float),
    (r'[0-9][0-9_]*' + _FSUFFIX, Number.Float),
    (r'[0-9][0-9_]*(?:' + _SUFFIX + r')?', Number.Integer),
    (r'[a-zA-Z_][a-zA-Z0-9_]*', _ident_action),
]


class WithLexer(RegexLexer):
    """Lexer for the With programming language."""

    name = 'With'
    aliases = ['with']
    filenames = ['*.with']
    mimetypes = ['text/x-with']
    version_added = '2.22'
    url = 'https://github.com/withlang-dev/with'

    tokens = {
        'root': list(_ROOT),
        'string': [
            (r'"', String, '#pop'),
            *_ESCAPES,
            (r'[^"\\]+', String),
        ],
        'triple-string': [
            (r'"""', String, '#pop'),
            *_ESCAPES,
            (r'[^"\\]+', String),
            (r'"', String),
        ],
        'raw-string-0': [
            (r'"', String, '#pop'),
            (r'[^"]+', String),
        ],
        'raw-string-h': [
            (r'"#+', String, '#pop'),
            (r'[^"]+', String),
            (r'"(?!#)', String),
        ],
        'fstring': [
            (r'"', String.Interpol, '#pop'),
            (r'\{\{', String.Escape),          # §15.4 escaped braces
            (r'\}\}', String.Escape),
            *_ESCAPES,
            (r'\{', String.Interpol, 'fstring-interp'),
            (r'[^"{}\\]+', String),            # literal text is String
            (r'\}(?!\})', String),
        ],
        'fstring-interp': [
            (r'\}', String.Interpol, '#pop'),
            (r'\{', Punctuation, 'interp-nested'),   # nested braces keep depth
            (r'\\"', String, 'interp-str-esc'),
            include('root'),                   # ':' fmt-spec handled by hook
        ],
        'interp-nested': [
            (r'\{', Punctuation, '#push'),
            (r'\}', Punctuation, '#pop'),
            (r'\\"', String, 'interp-str-esc'),
            include('root'),
        ],
        'interp-str-esc': [
            (r'\\"', String, '#pop'),
            (r'\\.', String),
            (r'[^\\]+', String),
        ],
        'fstring-fmt': [
            (r'\}', String.Interpol, '#pop:2'),
            (r'[^}"\n]+', String.Interpol),    # fill/align/#/0/width/.prec/mode
        ],
    }

    _CODE_STATES = frozenset(('root', 'fstring-interp', 'interp-nested'))
    _fmt_ahead = re.compile(r'[^{}"\\]*\}')

    # --- context tables ported from src/Lexer.with -------------------------

    _OP_KINDS = {
        '=': 'EQ', '==': 'EQ_EQ', '!=': 'BANG_EQ', '!': 'BANG',
        '=~': 'EQ_TILDE', '!~': 'BANG_TILDE', '=>': 'FAT_ARROW', '->': 'ARROW',
        '|>': 'PIPE_GT', '<|': 'LT_PIPE', '+': 'PLUS', '-': 'MINUS',
        '*': 'STAR', '%': 'PERCENT', '/': 'SLASH', '/=': 'SLASH_EQ',
        '+%': 'PLUS_WRAP', '-%': 'MINUS_WRAP', '*%': 'STAR_WRAP',
        '+|': 'PLUS_SAT', '-|': 'MINUS_SAT', '*|': 'STAR_SAT',
        '?': 'QUESTION', '?.': 'QUESTION_DOT', '??': 'QUESTION_QUESTION',
        '<': 'LT', '>': 'GT', '<=': 'LT_EQ', '>=': 'GT_EQ',
        '&': 'AMP', '|': 'PIPE', '^': 'CARET',
    }
    _PUNCT_KINDS = {
        '(': 'L_PAREN', ')': 'R_PAREN', '[': 'L_BRACKET', ']': 'R_BRACKET',
        '{': 'L_BRACE', '}': 'R_BRACE', ':': 'COLON', ',': 'COMMA',
        ';': 'SEMICOLON', '.': 'DOT',
    }
    # lexer_slash_starts_regex(prev_tag), plus prev < 0 (start of file).
    _REGEX_PREV = frozenset((
        None, 'EQ', 'EQ_EQ', 'BANG_EQ', 'BANG', 'COLON', 'COMMA', 'SEMICOLON',
        'L_PAREN', 'L_BRACKET', 'L_BRACE', 'ARROW', 'FAT_ARROW', 'PIPE_GT',
        'LT_PIPE', 'PLUS', 'MINUS', 'STAR', 'PERCENT', 'PLUS_WRAP',
        'MINUS_WRAP', 'STAR_WRAP', 'PLUS_SAT', 'MINUS_SAT', 'STAR_SAT',
        'QUESTION', 'QUESTION_DOT', 'QUESTION_QUESTION', 'LT', 'GT', 'LT_EQ',
        'GT_EQ', 'AMP', 'PIPE', 'CARET', 'KW_return', 'KW_if', 'KW_while',
        'KW_for', 'KW_match', 'KW_let', 'KW_var', 'KW_with', 'KW_in',
        'KW_and', 'KW_or', 'KW_not', 'EQ_TILDE', 'BANG_TILDE',
    ))
    _KIND_CACHE = {}

    def __init__(self, **options):
        super().__init__(**options)
        # One combined regex per state (as upstream Pygments does), with
        # numeric backreferences renumbered for the combined pattern.
        self._compiled = {}
        for state in self.tokens:
            parts, actions = [], []
            groups_before = 0
            for k, rule in enumerate(self._resolve(state, set())):
                rx, action = rule[0], rule[1]
                new_state = rule[2] if len(rule) > 2 else None
                ngroups = re.compile(rx).groups
                if ngroups and re.search(r'\\[0-9]', rx):
                    rx = re.sub(r'\\([0-9]+)',
                                lambda mm: '\\' + str(int(mm.group(1)) + groups_before + 1),
                                rx)
                parts.append('(?P<w%d>%s)' % (k, rx))
                actions.append((action, new_state))
                groups_before += ngroups + 1
            self._compiled[state] = (re.compile('|'.join(parts), re.DOTALL), actions)

    def _resolve(self, state, seen):
        if state in seen:
            return []
        seen = seen | {state}
        out = []
        for rule in self.tokens[state]:
            if isinstance(rule, str):          # include('state')
                out.extend(self._resolve(rule, seen))
            else:
                out.append(rule)
        return out

    @staticmethod
    def _kind(tok, val):
        """Pseudo token tag mirroring TokenKind, for context decisions."""
        cat = WithLexer._KIND_CACHE.get(tok)
        if cat is None:
            if tok in Text:
                cat = 'text'
            elif tok in Comment:
                cat = 'comment'
            elif tok is Operator:
                cat = 'op'
            elif tok is Punctuation:
                cat = 'punct'
            elif tok in Keyword:
                cat = 'kw'
            elif tok in Name:
                cat = 'name'
            elif tok in String:
                cat = 'str'
            elif tok in Number:
                cat = 'lit'
            elif tok is Error:
                cat = 'invalid'
            else:
                cat = 'other'
            WithLexer._KIND_CACHE[tok] = cat
        if cat == 'text':
            return 'NEWLINE' if '\n' in val else 'SPACE'
        if cat == 'comment':
            return 'COMMENT'
        if cat == 'op':
            return WithLexer._OP_KINDS.get(val, 'OP')
        if cat == 'punct':
            return WithLexer._PUNCT_KINDS[val]
        if cat == 'kw':
            return 'CONST' if tok is Keyword.Constant else 'KW_' + val
        if cat == 'name':
            return 'LABEL' if tok in Name.Label else 'IDENT'
        if cat == 'str':
            if tok is String.Interpol and val == '{':
                return 'L_BRACE'
            if tok is String.Interpol and val == '}':
                return 'R_BRACE'
            return 'LIT'
        if cat == 'lit':
            return 'LIT'
        if cat == 'invalid':
            return 'INVALID'
        return 'OTHER'

    @staticmethod
    def _word_is_keyword_here(word, prev, nxt, after_brackets, in_type_decl):
        """Port of lexer_word_is_keyword_here (§29.11, D235)."""
        before_name = nxt == 'IDENT'
        if word == 'gen':
            return nxt in ('KW_fn', 'KW_mut', 'KW_move', 'KW_async',
                           'KW_unsafe', 'KW_comptime')
        if word in ('where', 'dyn', 'error', 'implicit'):
            return before_name
        if word == 'extend':
            return before_name or (nxt == 'L_BRACKET'
                                   and after_brackets == 'IDENT')
        if word == 'global':
            return before_name or nxt == 'KW_var'
        if word == 'module':
            return before_name and prev in ('EOF', 'NEWLINE', 'COMMENT')
        if word in ('opaque', 'union', 'ephemeral'):
            return in_type_decl and prev in ('IDENT', 'R_BRACKET', 'EQ')
        if word == 'c_import':
            return prev == 'KW_use' and nxt == 'L_PAREN'
        return True

    @staticmethod
    def _after_brackets(kinds, open_idx):
        """Port of lexer_after_brackets: tag after the matching ']'."""
        depth = 0
        for k in kinds[open_idx:]:
            if k == 'SPACE':
                continue
            if depth == 0 and k != 'L_BRACKET':
                return k
            if k == 'NEWLINE':
                return 'EOF'
            if k == 'L_BRACKET':
                depth += 1
            elif k == 'R_BRACKET':
                depth -= 1
        return 'EOF'

    def _contextual_pass(self, out, kinds):
        """Port of lexer_contextual_words: one walk, each word judged when
        the token after it is seen. `prev` is the *original* tag, as in the
        reference lexer. A synthetic EOF judges the final token."""
        prev = 'EOF'
        held = None
        in_type_decl = False
        for idx in range(len(kinds) + 1):
            kind = kinds[idx] if idx < len(kinds) else 'EOF'
            if kind == 'SPACE':
                continue
            if held is not None:
                _, htok, hval = out[held]
                hkind = kinds[held]
                if htok is Keyword and hval in _CONTEXTUAL:
                    after = 'EOF'
                    if hval == 'extend' and kind == 'L_BRACKET':
                        after = self._after_brackets(kinds, idx)
                    if not self._word_is_keyword_here(
                            hval, prev, kind, after, in_type_decl):
                        out[held] = (out[held][0], Name, hval)
                if hkind in ('KW_type', 'KW_enum'):
                    in_type_decl = True
                if hkind == 'NEWLINE':
                    in_type_decl = False
                prev = hkind
            held = idx

    @staticmethod
    def _scan_regex(text, start):
        """Port of lex_regex: escapes, one character class level, no bare
        newline. Returns (end, parts, None) or (None, None, error_end)."""
        n = len(text)
        i = start + 1
        in_class = False
        parts = []
        run = i
        while i < n:
            c = text[i]
            if c == '\\':
                if i + 1 < n:
                    if run < i:
                        parts.append((run, String.Regex, text[run:i]))
                    parts.append((i, String.Escape, text[i:i + 2]))
                    i += 2
                    run = i
                    continue
                i += 1
                continue
            if c == '[':
                in_class = True
            elif c == ']' and in_class:
                in_class = False
            elif c == '/' and not in_class:
                if run < i:
                    parts.append((run, String.Regex, text[run:i]))
                j = i + 1
                while j < n and (text[j].isascii() and
                                 (text[j].isalnum() or text[j] == '_')):
                    j += 1
                parts.append((i, String.Regex, text[i:j]))
                return j, parts, None
            elif c == '\n':
                return None, None, i
            i += 1
        return None, None, n

    @staticmethod
    def _scan_interp_str(text, start):
        # Reference f_expr_in_string: a backslash run of length R before a quote
        # opens a nested string iff R//2 == 0, and closes it iff (R//2)%2 == 0.
        n = len(text)
        i = start
        while i < n and text[i] == '\\':
            i += 1
        R = i - start
        if i < n and text[i] == '"':
            if R // 2 == 0:
                i += 1                      # opening quote
                while i < n:
                    if text[i] == '\\':
                        b2 = i
                        while i < n and text[i] == '\\':
                            i += 1
                        if i < n and text[i] == '"':
                            R2 = i - b2
                            i += 1
                            if (R2 // 2) % 2 == 0:
                                return i, [(start, String, text[start:i])]
                            continue
                        continue
                    i += 1
                return n, [(start, String, text[start:n])]   # unclosed
            i += 1                          # run+quote is content, not an open
            return i, [(start, String.Interpol, text[start:i])]
        return i, [(start, String.Interpol, text[start:i])]

    @staticmethod
    def _transition(statestack, new_state):
        items = new_state if isinstance(new_state, tuple) else (new_state,)
        for state in items:
            if state == '#pop':
                if len(statestack) > 1:
                    statestack.pop()
            elif state.startswith('#pop:'):
                count = int(state[5:])
                for _ in range(min(count, len(statestack) - 1)):
                    statestack.pop()
            elif state == '#push':
                statestack.append(statestack[-1])
            else:
                statestack.append(state)

    def get_tokens_unprocessed(self, text=None, stack=('root',)):
        text = text or ''
        out = []
        kinds = []
        has_contextual = False
        pos = 0
        n = len(text)
        statestack = list(stack)
        prev = None          # last significant pseudo tag (last_sig_tag)
        line_start = True    # #2233: first token on its line
        depth = 0            # #2233: bracket depth of ( [ {
        interp_base = []     # bracket depth when each f-string interp began

        def emit(idx, tok, val):
            nonlocal prev, line_start, depth, has_contextual
            if tok is Keyword and val in _CONTEXTUAL:
                has_contextual = True
            out_append((idx, tok, val))
            kind = kind_of(tok, val)
            kinds_append(kind)
            if kind == 'SPACE':
                return
            if kind == 'NEWLINE':
                line_start = True
                return
            if kind == 'COMMENT':
                return
            line_start = False
            prev = kind
            if tok is Punctuation:
                if val in ('(', '[', '{'):
                    depth += 1
                elif val in (')', ']', '}') and depth > 0:
                    depth -= 1

        kind_of = self._kind
        out_append = out.append
        kinds_append = kinds.append
        compiled = self._compiled
        code_states = self._CODE_STATES
        fmt_ahead = self._fmt_ahead.match
        state = statestack[-1]
        master, actions = compiled[state]
        code = state in code_states

        while pos < n:
            c = text[pos]

            # Slash hook: comments first, then regex-vs-division (#2233/#2525).
            if c == '/' and code and not text.startswith('//', pos):
                if (line_start and depth == 0) or prev in self._REGEX_PREV:
                    end, parts, err_end = self._scan_regex(text, pos)
                    if end is not None:
                        emit(pos, String.Regex, '/')
                        for p in parts:
                            emit(*p)
                        pos = end
                    else:
                        emit(pos, Error, text[pos:err_end])
                        pos = err_end
                elif text.startswith('/=', pos):
                    emit(pos, Operator, '/=')
                    pos += 2
                else:
                    emit(pos, Operator, '/')
                    pos += 1
                continue

            # Tuple index after '.' / '?.' (#1450): digits only, never a float.
            if code and c.isdigit() and c.isascii() and prev in ('DOT', 'QUESTION_DOT'):
                j = pos
                while j < n and text[j].isdigit() and text[j].isascii():
                    j += 1
                emit(pos, Number.Integer, text[pos:j])
                pos = j
                continue

            # ':' inside an interpolation starts a format spec (§15.4.1) only
            # at the interpolation's own brace/paren/bracket level.
            if (state == 'fstring-interp' and c == ':'
                    and interp_base and depth == interp_base[-1]
                    and fmt_ahead(text, pos + 1)):
                emit(pos, String.Interpol, ':')
                statestack.append('fstring-fmt')
                state = 'fstring-fmt'
                master, actions = compiled[state]
                code = False
                pos += 1
                continue

            # Escaped-quote nested string / backslash run inside an interpolation.
            if state in ('fstring-interp', 'interp-nested') and c == '\\':
                end, parts = self._scan_interp_str(text, pos)
                for pt in parts:
                    emit(*pt)
                pos = end
                continue
            m = master.match(text, pos)
            if m is not None:
                action, new_state = actions[int(m.lastgroup[1:])]
                if callable(action):
                    for item in action(self, m):
                        emit(*item)
                elif action is not None:
                    emit(m.start(), action, m.group())
                end = m.end()
                if new_state is not None:
                    self._transition(statestack, new_state)
                    state = statestack[-1]
                    master, actions = compiled[state]
                    code = state in code_states
                    cnt = statestack.count('fstring-interp')
                    while len(interp_base) < cnt:
                        interp_base.append(depth)
                    while len(interp_base) > cnt:
                        interp_base.pop()
                if end == pos:   # zero-width safety net
                    emit(pos, Error, text[pos])
                    end = pos + 1
                pos = end
            else:
                emit(pos, Error, text[pos])
                pos += 1

        if has_contextual:
            self._contextual_pass(out, kinds)
        yield from out