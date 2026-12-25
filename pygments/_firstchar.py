"""
    pygments._firstchar
    ~~~~~~~~~~~~~~~~~~~

    First-character dispatch for :class:`~pygments.lexer.RegexLexer`.

    A regex lexer tries every rule of the current state, in order, until one
    matches, but most attempts fail on the very first character.  For each
    state we therefore precompute a ``char -> rules`` table so the lexer only
    tries the rules that can possibly match the character at the current
    position.

    A rule is bucketed only when its pattern *provably* cannot match unless it
    starts with one of a known, finite set of characters, found by inspecting
    the compiled pattern's syntax tree.  Anything uncertain is "broad" and
    tried for every character, so first-match-wins behaviour is unchanged.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from importlib import import_module
import re

try:
    from re import _parser as sre_parse, _constants as sre
except ImportError:  # Python < 3.11
    import sre_parse
    import sre_constants as sre


#: Stands for every character that is not ASCII in a set of first characters.
#: It is not a character that a pattern starts with in practice, and if one
#: does, it is not ASCII either.
NON_ASCII = '\U0010ffff'

_ASCII_CHARS = [chr(i) for i in range(128)]


def _category(category, unicode):
    """The characters of a ``\\d``, ``\\s`` or ``\\w`` set, or None for any
    other category (the negated ones).
    """
    if category is sre.CATEGORY_DIGIT:
        chars = set('0123456789')
    elif category is sre.CATEGORY_SPACE:
        # with Unicode, \s also matches the separators \x1c to \x1f
        chars = {c for c in _ASCII_CHARS
                 if (c.isspace() if unicode else c in ' \t\n\r\x0b\x0c')}
    elif category is sre.CATEGORY_WORD:
        chars = {c for c in _ASCII_CHARS if c.isalnum() or c == '_'}
    else:
        return None
    if unicode:  # all three also match characters that are not ASCII
        chars.add(NON_ASCII)
    return chars


def _fold(chars, unicode):
    """The characters that match *chars* when case is ignored, or None if not
    all of them are ASCII.
    """
    folded = set()
    for char in chars:
        if char == NON_ASCII:
            folded.add(char)
        elif char >= '\x80':
            return None  # the case folding of re is beyond str.lower/upper
        else:
            folded.add(char.lower())
            folded.add(char.upper())
            # Four non-ASCII letters match an ASCII letter, with Unicode:
            # U+0130 and U+0131 (i), U+017F (s) and U+212A (k).
            if unicode and char in 'iIsSkK':
                folded.add(NON_ASCII)
    return folded


def _firsts(seq, flags):
    """Return ``(chars, nullable)`` for a parsed pattern sequence.

    ``chars`` is the set of possible first characters, or ``None`` if it
    cannot be bounded.  ``nullable`` is True if the sequence can match empty.
    *flags* are those of the pattern.
    """
    chars = set()
    for op, av in seq:
        c, nullable = _node(op, av, flags)
        if c is None:
            return None, True
        chars |= c
        if not nullable:
            return chars, False
    return chars, True


def _node(op, av, flags):
    """Return ``(chars, nullable)`` for a single syntax-tree node."""
    ignorecase = flags & re.IGNORECASE
    unicode = not flags & re.ASCII
    if op is sre.LITERAL:
        chars = {chr(av)}
        if ignorecase:
            chars = _fold(chars, unicode)
        return chars, False
    elif op is sre.IN:
        chars = set()
        for sop, sav in av:
            if sop is sre.LITERAL:
                chars.add(chr(sav))
            # Only expand small ranges; large (mostly Unicode) ranges bloat
            # the bucket table for no real dispatch benefit, so treat as broad.
            elif sop is sre.RANGE and sav[1] - sav[0] <= 512:
                chars.update(map(chr, range(sav[0], sav[1] + 1)))
            elif sop is sre.CATEGORY:
                category = _category(sav, unicode)
                if category is None:
                    return None, False
                chars |= category
            else:  # NEGATE, huge range, … give up
                return None, False
        if ignorecase:
            chars = _fold(chars, unicode)
        return chars, False
    elif op is sre.BRANCH:
        chars, nullable = set(), False
        for branch in av[1]:
            c, n = _firsts(branch, flags)
            if c is None:
                return None, True
            chars |= c
            nullable |= n
        return chars, nullable
    elif op is sre.SUBPATTERN:
        if av[1] or av[2]:  # inline flags, e.g. (?i:...)
            return None, True
        return _firsts(av[3], flags)
    elif op is sre.MAX_REPEAT or op is sre.MIN_REPEAT:
        c, n = _firsts(av[2], flags)
        return (None, True) if c is None else (c, n or av[0] == 0)
    elif op is sre.AT:  # ^ $ \b: zero-width, keep looking at the next node
        return set(), True
    elif op is sre.ASSERT:
        direction, pattern = av
        if direction == 1:
            # The text at the position has to start like a lookahead does,
            # if that cannot be empty.
            c, n = _firsts(pattern, flags)
            if c is not None and not n:
                return c, False
        return set(), True
    elif op is sre.ASSERT_NOT:  # zero-width as well
        return set(), True
    return None, True  # ANY, NOT_LITERAL, group references, ...

#: A set of first characters with more members than this is made of the
#: letters of the Unicode categories for the most part, such as the start of an
#: identifier.  A table with an entry for each of them is slow to build and
#: large, and only helps text with letters that are not ASCII.
_MAX_CHARS = 256


def _limited(chars):
    """Replace the non-ASCII characters of a very large set by NON_ASCII."""
    if len(chars) <= _MAX_CHARS:
        return chars
    return {char for char in chars if char < '\x80'} | {NON_ASCII}


def analyse_pattern(pattern):
    """First characters of a compiled pattern, or None if unknown/nullable.

    The result may have NON_ASCII for a set that has many non-ASCII
    characters.  This parses the pattern again, which is slow enough to be
    noticeable for the many patterns of a lexer.  The built-in lexers get the
    result from the data that ``scripts/gen_firstchars.py`` has made ahead of
    time.
    """
    chars, nullable = _firsts(sre_parse.parse(pattern.pattern, pattern.flags),
                              pattern.flags)
    return None if nullable or not chars else _limited(chars)


def encode_firsts(chars):
    """Encode the result of :func:`analyse_pattern` for the data modules.

    The result is None, or a string with the first and the last character of
    each range of characters, e.g. ``'azAZ__'`` for ``[a-zA-Z_]``.
    """
    if chars is None:
        return None
    ranges = []
    for code in sorted(map(ord, chars)):
        if ranges and code == ranges[-1][1] + 1:
            ranges[-1][1] = code
        else:
            ranges.append([code, code])
    return ''.join(chr(first) + chr(last) for first, last in ranges)


def _decode_firsts(encoded):
    chars = set()
    for first, last in zip(encoded[::2], encoded[1::2]):
        chars.update(map(chr, range(ord(first), ord(last) + 1)))
    return chars


_blake2b = None


def pattern_key(pattern, flags):
    """The key of a pattern in the data modules: a digest of its text and
    flags, so that the data of a pattern that has changed is not used.
    """
    global _blake2b
    if _blake2b is None:
        try:
            # hashlib takes much longer to import, and this is all we need
            from _blake2 import blake2b as _blake2b
        except ImportError:
            from hashlib import blake2b as _blake2b
    return _blake2b(f'{flags}:{pattern}'.encode('utf-8', 'surrogatepass'),
                    digest_size=8).hexdigest()


_MISSING = object()
_data_of_module = {}


def _load_data(module):
    """Return the pre-built first characters of the lexers in *module*.

    The result maps the :func:`pattern_key` of a pattern to its encoded first
    characters, see :func:`encode_firsts`.  It is empty for a module that is
    not one of the built-in lexer modules, or when there is no data for it.
    """
    try:
        return _data_of_module[module]
    except KeyError:
        pass
    data = {}
    package, _, name = module.rpartition('.')
    if package == 'pygments.lexers':
        try:
            data = import_module(f'pygments.lexers._firstchars.{name}').DATA
        except ImportError:
            pass
    _data_of_module[module] = data
    return data


def _pattern_firsts(match, data=None):
    """First characters of a compiled rule, or None if unknown/nullable.

    *data* is the pre-built result for the patterns of the lexer, if any.
    """
    try:
        pattern = match.__self__
        if data:
            encoded = data.get(pattern_key(pattern.pattern, pattern.flags),
                               _MISSING)
            if encoded is not _MISSING:
                return None if encoded is None else _decode_firsts(encoded)
        return analyse_pattern(pattern)
    except Exception:
        # we're doing an optional optimization, so don't let it break lexing
        return None


def _build(rules, data=None):
    """Build ``(buckets, broad)`` for one state's ``(match, ...)`` rules.

    ``buckets`` maps a character to the ordered rules to try for it; ``broad``
    is the rules to try for a character that is not in ``buckets``, and at end
    of input.  These are the rules that must be tried for any character, and
    those that start with any non-ASCII character, see NON_ASCII.
    Returns ``(None, rules)`` when no rule can be bucketed.
    """
    # Pair each rule with the characters it can start with (None = any char).
    firsts = [(rule, _pattern_firsts(rule[0], data)) for rule in rules]
    broad_idx = [i for i, (rule, chars) in enumerate(firsts) if chars is None]
    if len(broad_idx) == len(rules):
        return None, rules
    non_ascii_idx = [i for i, (rule, chars) in enumerate(firsts)
                     if chars is not None and NON_ASCII in chars]
    broad = [firsts[i][0] for i in sorted(broad_idx + non_ascii_idx)]

    # For every character, the indices of the rules that start with it.  Every
    # ASCII character gets a bucket if some rules start with any non-ASCII
    # character, as that is what a character without a bucket stands for.
    starting = {chr(i): [] for i in range(128)} if non_ascii_idx else {}
    for i, (rule, chars) in enumerate(firsts):
        if chars is not None:
            for ch in chars:
                if ch != NON_ASCII:
                    starting.setdefault(ch, []).append(i)
    for ch, idx in starting.items():
        if ch >= '\x80':
            idx.extend(non_ascii_idx)

    # A rule belongs in a character's bucket if it is broad (matches any char)
    # or explicitly starts with that character; keep the original rule order.
    # Characters with the same rules share one list.
    rule_list_by_starters = {}
    buckets = {}
    for ch, idx in starting.items():
        key = tuple(idx)
        rules_for_ch = rule_list_by_starters.get(key)
        if rules_for_ch is None:
            rules_for_ch = rule_list_by_starters[key] = [
                firsts[i][0] for i in sorted(set(broad_idx + idx))]
        buckets[ch] = rules_for_ch
    return buckets, broad


class TokenDefs(dict):
    """The processed token definitions ``{state: [rule, ...]}`` of a lexer.

    Besides the rules, it holds the first-character dispatch tables.  The table
    of a state is built the first time it is looked up, which happens when the
    lexer starts to tokenize in that state (the root state, or a state that a
    rule pushes onto the stack); states that the lexer never uses cost nothing.
    """

    __slots__ = ('_dispatch', 'module')

    def __init__(self, *args, module=None, **kwds):
        """*module* is the name of the module of the lexer, or of the built-in
        lexer that it inherits from, which selects the pre-built first
        characters of its patterns.
        """
        super().__init__(*args, **kwds)
        self.module = module
        self._dispatch = _FirstCharDispatch(self)

    @property
    def dispatch(self):
        """``{state: (buckets, broad)}``, filled in as states are used."""
        return self._dispatch


class _FirstCharDispatch(dict):
    """The first-character dispatch tables of a :class:`TokenDefs`, built on
    first access.
    """

    __slots__ = ('_tokendefs',)

    def __init__(self, tokendefs):
        super().__init__()
        self._tokendefs = tokendefs

    def __missing__(self, state):
        rules = self._tokendefs[state]  # KeyError for an unknown state
        try:
            module = getattr(self._tokendefs, 'module', None)
            entry = _build(rules, module and _load_data(module))
        except Exception:  # never let dispatch break lexing
            entry = None, rules
        self[state] = entry
        return entry


def state_dispatch(tokendefs):
    """Return the lazily built ``{state: (buckets, broad)}`` of *tokendefs*."""
    if isinstance(tokendefs, TokenDefs):
        return tokendefs.dispatch
    return _FirstCharDispatch(tokendefs)
