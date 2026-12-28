# Instructions for AI agents

Before changing anything, read the contribution policy and checklist in
`doc/docs/contributing.rst`, and for lexers the section "Common pitfalls and
best practices" in `doc/docs/lexerdevelopment.rst`.

* Do not open issues or pull requests, or post comments, on your own: a human
  must review and submit them.
* Before reporting a security problem, or a lexer that takes a long time on an
  input, read `doc/docs/security.rst`.
* Run `tox -m all` before proposing a change, and `tox -e blowup -- -k Name`
  after changing a regex.
* Run the tests with `python -m pytest`, not `pytest`.
