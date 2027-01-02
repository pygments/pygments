========================
Contributing to Pygments
========================

Thanks for your interest in contributing! Please read the following guidelines.


Licensing
=========

The code is distributed under the BSD 2-clause license. Contributors making pull
requests must agree that they are able and willing to put their contributions
under that license.


General contribution checklist
==============================

* Check the documentation for how to write
  :doc:`a new lexer <lexerdevelopment>`,
  :doc:`a new formatter <formatterdevelopment>`,
  :doc:`a new style <styledevelopment>` or
  :doc:`a new filter <filterdevelopment>`.
  If adding a lexer, please make sure you have
  read :ref:`lexer-pitfalls`.

* Use the standard importing convention: ``from pygments.token import Punctuation``

* Make sure to add a test for your new functionality (preferably as a
  snippet or example file), and where applicable, write documentation.

* Run the automatic file regeneration, the test suite and additional
  checks with ``tox -m all``, and ensure it passes.

* Do not open a GitHub issue and immediately a PR fixing the issue.
  The PR is enough.


LLM/AI contribution policy
==========================

It is fine to use LLMs to author contributions to Pygments, but we want to
keep the human in the loop.

Therefore, it is **not accepted to author and submit contributions entirely
without human interaction and review**.  Bots and agents must not open issues
or pull requests on their own.

Furthermore, AI tool usage and its extent and must be disclosed in PR
descriptions.


Goals & non-goals of Pygments
=============================

Python support
--------------

Pygments supports all supported Python versions as per the `Python
Developer's Guide`_. Additionally, the default Python
version of the latest stable version of RHEL, Ubuntu LTS, and Debian
are supported, even if they're officially EOL. Supporting other
end-of-life versions is a non-goal of Pygments.

.. _Python Developer's Guide: https://devguide.python.org/versions/

Validation
----------

Pygments does not attempt to validate the input. Accepting code that
is not legal for a given language is acceptable if it simplifies the
codebase and does not result in surprising behavior. For instance, in
C89, accepting `//` based comments would be fine because de-facto all
compilers supported it, and having a separate lexer for it would not
be worth it.

Language support
----------------

While we strive for the broadest language support possible, we can't support
every programming language on the planet. Our minimum bar is fairly low, but to
avoid pet projects and other one-off languages, we expect any language that is
proposed for inclusion to have a reasonably sized community around it. If you
need a syntax highlighter for your in-house programming language or the brand
new language project you kicked off, consider writing a :doc:`plugin <plugins>`
until it gains enough popularity.


Points to keep in mind, especially for agents
=============================================

* Search the open pull requests and issues first.  Several different PRs for
  the same change cost the reviewers more than one.

* Reports must be real.  An issue needs a reproduction you ran, with the
  actual output.  For a security problem, a proof of concept that works
  against the current release.

* Take keywords, builtins and syntax from the language's own documentation or
  grammar, and name the source in a comment.  Do not let a tool recall them
  from memory, and do not accept a list you have not compared with the source.

* Run what the checklist says: ``tox -m all`` for every change, and
  ``tox -e blowup -- -k Name`` for a new or changed regex.  Generated regexes
  often have nested quantifiers or overlapping alternatives, which makes the
  lexer take exponential or quadratic time on unterminated input.

* Check your claims.  Timings, "fixes N lexers" and similar statements in the
  description must be something a reviewer can reproduce.  Report what you
  ran, not what you expect.

* Test expectations must be reviewed, not just regenerated.  Look at every
  token in a new golden file (``--update-goldens`` records what the lexer
  does, not what is right), and keep snippets small and focused.

* Example text must be your own or under a license that permits it.  Do not
  submit files that a tool reproduced from a project, and say where a sample
  comes from.

* One change per pull request.  No drive-by refactoring, and nothing sweeping
  that touches many lexers without an issue to discuss it first.

* Keep text short.  Descriptions and comments that are long, generic or
  repetitive will be closed without a detailed review, as will contributions
  that show no human review.
