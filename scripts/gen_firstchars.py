"""
    scripts/gen_firstchars.py
    ~~~~~~~~~~~~~~~~~~~~~~~~~

    Regenerate the pre-built first characters of the lexer patterns in
    ``pygments/lexers/_firstchars/``.

    A RegexLexer looks at the first character of the text to find the rules
    that can match there.  To know what characters a pattern can start with, it
    has to parse the pattern, which takes a while for all the patterns of a
    lexer.  For the built-in lexers, this script does it once.  There is one
    data module for each lexer module, with the result for each pattern.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from importlib import import_module
import multiprocessing
import os
from pathlib import Path
import sys

top_src_dir = Path(__file__).parent.parent
pygments_package = top_src_dir / 'pygments'
sys.path.insert(0, str(pygments_package.parent.resolve()))

from pygments._firstchar import (  # noqa: E402
    analyse_pattern, encode_firsts, pattern_key)
from pygments.lexer import RegexLexer  # noqa: E402

lexers_dir = pygments_package / 'lexers'
data_dir = lexers_dir / '_firstchars'


def collect(cls, data, patterns):
    """Add the pattern of every rule of the lexer class *cls* to *data*, and
    to *patterns* to tell if two patterns have the same key.
    """
    cls()  # processes the token definitions
    if getattr(cls, 'token_variants', None):
        for variant in cls.tokens:
            cls.get_variant_tokens(variant)
    for tokendefs in cls._all_tokens.values():
        for rules in tokendefs.values():
            for match, _, _ in rules:
                pattern = match.__self__
                key = pattern_key(pattern.pattern, pattern.flags)
                same = patterns.setdefault(key, (pattern.pattern, pattern.flags))
                assert same == (pattern.pattern, pattern.flags), \
                    f'patterns {same!r} and {pattern.pattern!r} have the key {key}'
                if key not in data:
                    data[key] = encode_firsts(analyse_pattern(pattern))


def format_module(data):
    lines = ['DATA = {\n']
    for key, encoded in sorted(data.items()):
        lines.append(f'    {key!r}: {ascii(encoded)},\n')
    lines.append('}\n')
    return ''.join(lines)


def generate_module(stem):
    """Return the name and the contents of the data module for the lexer module
    *stem*, or None if it has no lexers with patterns.
    """
    module_name = f'pygments.lexers.{stem}'
    module = import_module(module_name)
    data = {}
    patterns = {}
    for obj in vars(module).values():
        if (isinstance(obj, type) and issubclass(obj, RegexLexer)
                and obj.__module__ == module_name):
            collect(obj, data, patterns)
    return (f'{stem}.py', format_module(data)) if data else None


def generate(jobs=1):
    """Return the contents of the data modules, as ``{file name: text}``.

    The lexer modules are independent of each other, so *jobs* processes can
    each do some of them.
    """
    stems = sorted(file.stem for file in lexers_dir.glob('[!_]*.py'))
    if jobs == 1:
        results = map(generate_module, stems)
    else:
        with multiprocessing.Pool(jobs) as pool:
            results = list(pool.imap(generate_module, stems))
    return dict(result for result in results if result)


def main():
    files = generate(jobs=os.cpu_count() or 1)
    data_dir.mkdir(exist_ok=True)
    for old in data_dir.glob('[!_]*.py'):
        if old.name not in files:
            old.unlink()
    for name, text in files.items():
        with open(data_dir / name, 'w', encoding='ascii', newline='\n') as file:
            file.write(text)
    print(f'{len(files)} files')


if __name__ == '__main__':
    main()
