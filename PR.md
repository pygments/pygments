# INI: Fix quoted continuation lines being treated as assignments

Fixes pygments/pygments#2844 (regression introduced in 2dad7c0e, first released in 2.19).

## Root cause

`IniLexer`'s quoted-value assignment rule

```python
(r'''(.*?)([ \t]*)([=:])([ \t]*)(["'])''', ..., "quoted_value")
```

is not anchored to the start of a line.  For a continuation line inside a
bracketed value such as

```ini
key = [
    'value2:',
]
```

the lazy key group `(.*?)` expands to `    'value2`, the colon is taken as the
assignment separator and the *closing* quote of `'value2:'` is taken as the
opening quote of a value.  The lexer then enters the `quoted_value` state on
`,`, which has no rule matching a bare comma, so the comma is emitted as
`Token.Error` (and the following lines are re-parsed as assignments).

Before 2dad7c0e there was no quoted-value rule, so these lines fell through to
the generic assignment/standalone rules and no `Error` token was produced.

## Fix

Skip the quoted-value rule when the line starts with a quote (after optional
blanks).  Such a line cannot be a `key = 'value'` assignment: the quote would
have to be part of the key.  This restores the pre-2.19 tokenization for
quote-prefixed continuation lines while leaving genuine quoted values
(including `{"json": "value"}`-style INI values, covered by
`tests/examplefiles/ini/2.19-regression.ini`) untouched.

## Tests

Regression case added to `tests/snippets/ini/test_quoted_entries.txt` (the
issue's reproducer, reduced).  Without the fix the golden output differs
because of the `Error` token; with the fix it matches.

- `pytest tests/snippets/ini tests/examplefiles/ini -q` → 6 passed
- Full suite: `5331 passed, 15 skipped, 3 warnings in 12.36s`
  (baseline on the same checkout before the change: `5331 passed, 15 skipped`)

## Notes

- A previous attempt, #3202, used the same kind of guard but was closed
  unmerged by its author without review; this patch adds the rationale and a
  regression test.
- Known remaining limitation (unchanged by this patch): a continuation line
  that does not itself start with a quote but contains `:` followed by a quote
  (e.g. `    value2:',`) can still enter `quoted_value` and produce an
  `Error` token.  Fully fixing that would require the `quoted_value` state to
  consume unquoted leftovers instead of erroring, which is left as a
  follow-up to keep this regression fix minimal.
