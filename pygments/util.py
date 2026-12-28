"""
    pygments.util
    ~~~~~~~~~~~~~

    Utility functions.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re
import functools
from io import TextIOWrapper
import html

from pygments.token import String


split_path_re = re.compile(r'[/\\ ]')
doctype_lookup_re = re.compile(r'''
    <!DOCTYPE\s+(
     [a-zA-Z_][a-zA-Z0-9]*
     (?: \s+      # optional in HTML5
     [a-zA-Z_][a-zA-Z0-9]*\s+
     "[^"]*")?
     )
     [^>]*>
''', re.DOTALL | re.MULTILINE | re.VERBOSE)
tag_re = re.compile(r'<([a-zA-Z][a-zA-Z0-9._:-]*)(\s[^>]*)?>.*?</\1\s*>',
                    re.IGNORECASE | re.DOTALL | re.MULTILINE)
xml_decl_re = re.compile(r'\s*<\?xml[^>]*\?>', re.I)


class ClassNotFound(ValueError):
    """Raised if one of the lookup functions didn't find a matching class."""


class OptionError(Exception):
    """
    This exception will be raised by all option processing functions if
    the type or value of the argument is not correct.
    """

def get_choice_opt(options, optname, allowed, default=None, normcase=False):
    """
    If the key `optname` from the dictionary is not in the sequence
    `allowed`, raise an error, otherwise return it.
    """
    string = options.get(optname, default)
    if normcase:
        string = string.lower()
    if string not in allowed:
        raise OptionError('Value for option {} must be one of {}'.format(optname, ', '.join(map(str, allowed))))
    return string


def get_bool_opt(options, optname, default=None):
    """
    Intuitively, this is `options.get(optname, default)`, but restricted to
    Boolean value. The Booleans can be represented as string, in order to accept
    Boolean value from the command line arguments. If the key `optname` is
    present in the dictionary `options` and is not associated with a Boolean,
    raise an `OptionError`. If it is absent, `default` is returned instead.

    The valid string values for ``True`` are ``1``, ``yes``, ``true`` and
    ``on``, the ones for ``False`` are ``0``, ``no``, ``false`` and ``off``
    (matched case-insensitively).
    """
    string = options.get(optname, default)
    if isinstance(string, bool):
        return string
    elif isinstance(string, int):
        return bool(string)
    elif not isinstance(string, str):
        raise OptionError(f'Invalid type {string!r} for option {optname}; use '
                          '1/0, yes/no, true/false, on/off')
    elif string.lower() in ('1', 'yes', 'true', 'on'):
        return True
    elif string.lower() in ('0', 'no', 'false', 'off'):
        return False
    else:
        raise OptionError(f'Invalid value {string!r} for option {optname}; use '
                          '1/0, yes/no, true/false, on/off')


def get_int_opt(options, optname, default=None):
    """As :func:`get_bool_opt`, but interpret the value as an integer."""
    string = options.get(optname, default)
    try:
        return int(string)
    except TypeError:
        raise OptionError(f'Invalid type {string!r} for option {optname}; you '
                          'must give an integer value')
    except ValueError:
        raise OptionError(f'Invalid value {string!r} for option {optname}; you '
                          'must give an integer value')

def get_list_opt(options, optname, default=None):
    """
    If the key `optname` from the dictionary `options` is a string,
    split it at whitespace and return it. If it is already a list
    or a tuple, it is returned as a list.
    """
    val = options.get(optname, default)
    if isinstance(val, str):
        return val.split()
    elif isinstance(val, (list, tuple)):
        return list(val)
    else:
        raise OptionError(f'Invalid type {val!r} for option {optname}; you '
                          'must give a list value')


def docstring_headline(obj):
    if not obj.__doc__:
        return ''
    res = []
    for line in obj.__doc__.strip().splitlines():
        if line.strip():
            res.append(" " + line.strip())
        else:
            break
    return ''.join(res).lstrip()


def make_analysator(f):
    """Return a static text analyser function that returns float values."""
    @functools.wraps(f)
    def text_analyse(text):
        try:
            rv = f(text)
        except Exception:
            return 0.0
        if not rv:
            return 0.0
        try:
            return min(1.0, max(0.0, float(rv)))
        except (ValueError, TypeError):
            return 0.0
    return staticmethod(text_analyse)


def shebang_matches(text, regex):
    r"""Check if the given regular expression matches the last part of the
    shebang if one exists.

        >>> from pygments.util import shebang_matches
        >>> shebang_matches('#!/usr/bin/env python', r'python(2\.\d)?')
        True
        >>> shebang_matches('#!/usr/bin/python2.4', r'python(2\.\d)?')
        True
        >>> shebang_matches('#!/usr/bin/python-ruby', r'python(2\.\d)?')
        False
        >>> shebang_matches('#!/usr/bin/python/ruby', r'python(2\.\d)?')
        False
        >>> shebang_matches('#!/usr/bin/startsomethingwith python',
        ...                 r'python(2\.\d)?')
        True

    It also checks for common windows executable file extensions::

        >>> shebang_matches('#!C:\\Python2.4\\Python.exe', r'python(2\.\d)?')
        True

    Parameters (``'-f'`` or ``'--foo'`` are ignored so ``'perl'`` does
    the same as ``'perl -e'``)

    Note that this method automatically searches the whole string (eg:
    the regular expression is wrapped in ``'^$'``)
    """
    index = text.find('\n')
    if index >= 0:
        first_line = text[:index].lower()
    else:
        first_line = text.lower()
    if first_line.startswith('#!'):
        try:
            found = [x for x in split_path_re.split(first_line[2:].strip())
                     if x and not x.startswith('-')][-1]
        except IndexError:
            return False
        regex = re.compile(rf'^{regex}(\.(exe|cmd|bat|bin))?$', re.IGNORECASE)
        if regex.search(found) is not None:
            return True
    return False


def _search_doctype(text):
    """Search `text` for a DOCTYPE declaration.

    The search stops at the last ``>``, so that the ``[^>]*`` in the regex
    does not rescan the buffer from every ``<!DOCTYPE``.
    """
    end = text.rfind('>')
    if end < 0:
        return None
    return doctype_lookup_re.search(text, 0, end + 1)


def doctype_matches(text, regex):
    """Check if the doctype matches a regular expression (if present).

    Note that this method only checks the first part of a DOCTYPE.
    eg: 'html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN"'
    """
    m = _search_doctype(text)
    if m is None:
        return False
    doctype = m.group(1)
    return re.compile(regex, re.I).match(doctype.strip()) is not None


def html_doctype_matches(text):
    """Check if the file looks like it has a html doctype."""
    return doctype_matches(text, r'html')


_looks_like_xml_cache = {}


def looks_like_xml(text):
    """Check if a doctype exists or if we have some tags."""
    if xml_decl_re.match(text):
        return True
    key = hash(text)
    try:
        return _looks_like_xml_cache[key]
    except KeyError:
        m = _search_doctype(text)
        if m is not None:
            return True
        rv = tag_re.search(text[:1000]) is not None
        _looks_like_xml_cache[key] = rv
        return rv


def surrogatepair(c):
    """Given a unicode character code with length greater than 16 bits,
    return the two 16 bit surrogate pair.
    """
    # From example D28 of:
    # http://www.unicode.org/book/ch03.pdf
    return (0xd7c0 + (c >> 10), (0xdc00 + (c & 0x3ff)))


def format_lines(var_name, seq, raw=False, indent_level=0):
    """Formats a sequence of strings for output."""
    lines = []
    base_indent = ' ' * indent_level * 4
    inner_indent = ' ' * (indent_level + 1) * 4
    lines.append(base_indent + var_name + ' = (')
    if raw:
        # These should be preformatted reprs of, say, tuples.
        for i in seq:
            lines.append(inner_indent + i + ',')
    else:
        for i in seq:
            # Force use of single quotes
            r = repr(i + '"')
            lines.append(inner_indent + r[:-2] + r[-1] + ',')
    lines.append(base_indent + ')')
    return '\n'.join(lines)


def duplicates_removed(it, already_seen=()):
    """
    Returns a list with duplicates removed from the iterable `it`.

    Order is preserved.
    """
    lst = []
    seen = set(already_seen)
    for i in it:
        if i in seen:
            continue
        lst.append(i)
        seen.add(i)
    return lst


class Future:
    """Generic class to defer some work.

    Handled specially in RegexLexerMeta, to support regex string construction at
    first use.
    """
    def get(self):
        raise NotImplementedError


def load_class_from_file(filename, classname, kind, options=None):
    """Run the file *filename* and return the class *classname* from it.

    This is what ``load_lexer_from_file()`` and the functions for formatters,
    styles and filters do; *kind* is the name of the sort of class for the
    error messages.  If *options* is a dict, an instance of the class is
    created with it and returned.

    Raises :exc:`ClassNotFound` if there are any problems with the file or
    the class.
    """
    try:
        # This empty dict will contain the namespace for the exec'd file
        custom_namespace = {}
        with open(filename, 'rb') as f:
            exec(f.read(), custom_namespace)
        # Retrieve the class `classname` from that namespace
        if classname not in custom_namespace:
            raise ClassNotFound(f'no valid {classname} class found in {filename}')
        cls = custom_namespace[classname]
        if options is None:
            return cls
        # And finally instantiate it with the options
        return cls(**options)
    except OSError as err:
        raise ClassNotFound(f'cannot read {filename}: {err}')
    except ClassNotFound:
        raise
    except Exception as err:
        raise ClassNotFound(f'error when loading custom {kind}: {err}')


def guess_decode(text):
    """Decode *text* with guessed encoding.

    First try UTF-8; this should fail for non-UTF-8 encodings.
    Then try the preferred locale encoding.
    Fall back to latin-1, which always works.
    """
    try:
        text = text.decode('utf-8')
        return text, 'utf-8'
    except UnicodeDecodeError:
        try:
            import locale
            prefencoding = locale.getpreferredencoding()
            text = text.decode(prefencoding)
            return text, prefencoding
        except (UnicodeDecodeError, LookupError):
            text = text.decode('latin1')
            return text, 'latin1'


_encoding_map = [(b'\xef\xbb\xbf', 'utf-8'),
                 (b'\xff\xfe\0\0', 'utf-32'),
                 (b'\0\0\xfe\xff', 'utf-32be'),
                 (b'\xff\xfe', 'utf-16'),
                 (b'\xfe\xff', 'utf-16be')]


def decode_text(text, encoding):
    """Decode the bytes *text* with the encoding option *encoding*.

    Besides the name of a codec, *encoding* can be ``'guess'``, which uses
    :func:`guess_decode`, or ``'chardet'``, which uses the chardet library
    unless the text starts with a byte order mark.
    """
    if encoding == 'guess':
        return guess_decode(text)[0]
    if encoding == 'chardet':
        try:
            import chardet
        except ImportError as e:
            raise ImportError('To enable chardet encoding guessing, '
                              'please install the chardet library '
                              'from http://chardet.feedparser.org/') from e
        # check for BOM first
        for bom, bom_encoding in _encoding_map:
            if text.startswith(bom):
                return text[len(bom):].decode(bom_encoding, 'replace')
        # no BOM found, so use chardet
        enc = chardet.detect(text[:1024])  # Guess using first 1KB
        return text.decode(enc.get('encoding') or 'utf-8', 'replace')
    return text.decode(encoding)


def guess_decode_from_terminal(text, term):
    """Decode *text* coming from terminal *term*.

    First try the terminal encoding, if given.
    Then try UTF-8.  Then try the preferred locale encoding.
    Fall back to latin-1, which always works.
    """
    if getattr(term, 'encoding', None):
        try:
            text = text.decode(term.encoding)
        except UnicodeDecodeError:
            pass
        else:
            return text, term.encoding
    return guess_decode(text)


def terminal_encoding(term):
    """Return our best guess of encoding for the given *term*."""
    if getattr(term, 'encoding', None):
        return term.encoding
    import locale
    return locale.getpreferredencoding()


class UnclosingTextIOWrapper(TextIOWrapper):
    # Don't close underlying buffer on destruction.
    def close(self):
        self.flush()


#: Caret notation for the C0 control characters and ``DEL``, plus ``cat -v``'s
#: ``M-`` notation for the C1 controls, as used by ``cat -v`` and pagers.
#: Tab and newline are left alone.
_control_escape_table = {i: '^' + chr(i + 0x40) for i in range(0x20)}
del _control_escape_table[0x09], _control_escape_table[0x0a]
_control_escape_table[0x7f] = '^?'
_control_escape_table.update({i: 'M-^' + chr(i - 0x40)
                              for i in range(0x80, 0xa0)})


def escape_control_chars(string) -> str:
    """Return a version of `string` in which the C0 control characters,
    ``DEL`` and the C1 control characters are replaced by their caret
    notation, so ``ESC`` becomes ``^[`` and 8-bit ``CSI`` (``U+009B``)
    becomes ``M-^[``.

    Tab and newline are kept as they are. Formatters whose output is read as
    control sequences need this for the same reason the markup formatters need
    `html_escape`.
    """
    if string.isprintable():
        return string  # nothing to escape, and much faster than translate()
    return string.translate(_control_escape_table)


def html_escape(string, quote=True) -> str:
    """Return a safe version of the passed `string`,
    and an empty string if `None`.

    `NoneType` is not supported by `html.escape`, as `html.escape`
    uses the built-in `replace` function on `string`, so we need to
    check for it first.

    Optional flag quote is true by default, which also escapes
    double and single quotes.
    See https://docs.python.org/3/library/html.html#html.escape for more details.
    """
    if string is not None:
        # TODO: Eventually, check that string is a str, and if not, print a
        #       warning or error here.
        return html.escape(str(string), quote=quote)
    return ''


def escape_option(string, raw=False) -> str:
    """Return the string option value `string` in the form that is put into
    markup output: escaped, or as it is if `raw` is true (the
    ``raw_options`` option of the HTML and SVG formatters).  `None` gives an
    empty string either way.
    """
    if raw:
        return '' if string is None else string
    return html_escape(string)



def heredoc_rule(start=r'<<', indent='', suffix=r'[^\n]*', suffix_action=String,
                 name=r'\w+', end=r'$', space=r'[^\S\n]*'):
    r"""
    Return the rule, a regex and its action, for a here-document, from its
    delimiter to the line that ends it, or to the end of the text if there is
    no such line.

    `start` is the operator, `indent` the blanks that may come before the
    terminating line, as ``\t*`` for ``<<-``, `suffix` the part of the first
    line after the delimiter up to its end, which is lexed by `suffix_action`,
    `name` the name of the delimiter, `end` what must follow the name on the
    terminating line, and `space` what may be between the operator and the
    delimiter.

    The name of the delimiter and the name on the terminating line are
    `String.Delimiter`, and the rest is `String`.  The regex has the groups

    1. the operator and the space,
    2. the quote of the delimiter,
    3. the delimiter, with a backslash in front of it as in ``<<\EOF``,
    4. the name in it,
    5. the quote after the delimiter,
    6. the suffix,
    7. the body, from the end of the first line to the name on the
       terminating line, and
    8. the name on the terminating line,

    where 8 is missing if the here-document is not terminated.

    The lookahead in the regex rejects a delimiter whose line has no end in
    one scan, and not by trying the groups for each `start` in a text.  The
    end of the text is the end of the line, so that the here-document on the
    last line of a text without a final newline has an empty body.
    """
    from pygments.lexer import bygroups  # not at the top, as it imports util
    regex = (rf'(?={start}{space}[\'"]?\\?{name}\b[\'"]?{suffix}(?:\n|\Z))'
             rf'({start}{space})([\'"]?)(\\?({name}))\b(\2)({suffix})(?=\n|\Z)'
             rf'((?:\n(?!{indent}\4{end})[^\n]*)*(?:\n{indent}(?=\4{end}))?)'
             rf'(?:(\4){end})?')
    return (regex, bygroups(String, String, String.Delimiter, None, String,
                            suffix_action, String, String.Delimiter))
