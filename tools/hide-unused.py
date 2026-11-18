"""Hide the definitions a module file gives that no other file names.

  python3 tools/hide-unused.py [--write] FILE...

Each top-level `define`, `define*` or `define-rec` of FILE (outside a
`hide`) whose names appear in no other of Heist's files is wrapped in
`(hide ...)`: the file still uses it, but its module no longer gives it, so
its `.fasl` is smaller and its clients read a smaller type
(docs/survey-modules-macros.md, M2). A name counts as used if it is a token
of any other file Heist's code or tests could name it from: `.fx`, `.scm`,
`.rs`, `.sh`, `.py`, and `bin/`; not `fixpt/` or `docs/`. That is
conservative: a name in another file's comment keeps it given.

Types, effects and macros are not hidden (a hidden type that an earlier
type names is refused: docs/requests/should-work.md §15). Run it on module
files only, not on kit (a library) or s7st's and the CFA's programs.
Without `--write`, says what it would hide.
"""
import os, re, sys

HEIST = os.path.normpath(os.path.join(os.path.dirname(__file__), '..'))
EXTS = ('.fx', '.scm', '.rs', '.sh', '.py')
TOKEN = re.compile(r"[^\s()\[\]\"';`,]+")


def other_files():
    for root, dirs, files in os.walk(HEIST):
        rel = os.path.relpath(root, HEIST)
        top = rel.split(os.sep)[0]
        if top in ('fixpt', 'docs', 'target', '.git'):
            dirs[:] = []
            continue
        for f in files:
            if f.endswith(EXTS) or top == 'bin':
                yield os.path.join(root, f)


def tokens(text):
    out = set()
    for t in TOKEN.findall(text):
        out.add(t)
        out.update(t.split('::'))
    return out


def form_end(s, i):
    depth = 0
    while True:
        c = s[i]
        if c == ';':
            i = s.index('\n', i)
            continue
        if c == '"':
            i += 1
            while s[i] != '"':
                i += 2 if s[i] == '\\' else 1
        elif c == '#' and s[i + 1] == '\\':
            i += 3
            while s[i].isalnum() or s[i] == '-':
                i += 1
            continue
        elif c == '#' and s[i + 1] == '|':
            i = s.index('|#', i) + 1
        elif c == '(':
            depth += 1
        elif c == ')':
            depth -= 1
            if depth == 0:
                return i + 1
        i += 1


def top_forms(s):
    """(start, end) of each top-level form that is a list."""
    i = 0
    while i < len(s):
        c = s[i]
        if c == ';':
            i = s.index('\n', i) + 1 if '\n' in s[i:] else len(s)
        elif c == '#' and s.startswith('#|', i):
            i = s.index('|#', i) + 2
        elif c == '"':
            j = i + 1
            while s[j] != '"':
                j += 2 if s[j] == '\\' else 1
            i = j + 1
        elif c == '(':
            j = form_end(s, i)
            yield i, j
            i = j
        else:
            i += 1


def names_defined(form):
    m = re.match(r'\((define\*?|define-rec)\s', form)
    if not m:
        return None
    if m.group(1) != 'define-rec':
        n = re.match(r'\(define\*?\s+\(?([^\s()]+)', form)
        return [n.group(1)] if n else None
    # (define-rec (name type value) ...): each binding's first token
    body = form[m.end():]
    names, i = [], 0
    while i < len(body):
        if body[i] == '(':
            j = form_end(body, i)
            n = re.match(r'\(\s*([^\s()]+)', body[i:j])
            if n:
                names.append(n.group(1))
            i = j
        elif body[i] == ')':
            break
        else:
            i += 1
    return names or None


def main(argv):
    write = '--write' in argv
    files = [os.path.abspath(a) for a in argv if not a.startswith('--')]
    texts = {f: open(f).read() for f in other_files()}
    toks = {f: tokens(t) for f, t in texts.items()}
    total = 0
    for f in files:
        s = open(f).read()
        used = set().union(*(t for g, t in toks.items() if os.path.abspath(g) != f))
        edits, hidden = [], []
        for a, b in top_forms(s):
            ns = names_defined(s[a:b])
            if ns and not any(n in used for n in ns):
                edits.append((a, b))
                hidden += ns
        given = sum(1 for a, b in top_forms(s) if names_defined(s[a:b]))
        print(f'{os.path.relpath(f, HEIST):24} hides {len(edits):4} of {given:4} definitions')
        total += len(edits)
        if write and edits:
            for a, b in reversed(edits):
                s = s[:a] + '(hide ' + s[a:b] + ')' + s[b:]
            open(f, 'w').write(s)
    print(f'{total} hidden')


if __name__ == '__main__':
    main(sys.argv[1:])
