"""Heist's module files rewritten to copy a record with `product-with`
(kit/records.fx) where a `product` copies most of its fields from one
variable (docs/macros.md, "Records").

  updaters.py [--write] [--min N] FILE...   (N: a file's least saving, 200)

A site is `(product (f1 v1) ... (fn vn))` whose fields are, in order, those
of some `productof` type Heist defines, and where some `vi` is `(extract x
fi)` for one variable `x`. It becomes `(T-but x (fj vj) ...)`, naming only
the fields it changes, where `T` is the type and `T-but` is the file's own
`syntax-rules` macro over kit's `product-with`:

  (define-syntax T-but (macro (_ expr (label expr) ...) expr)
    (syntax-rules ((_ e (g v) ...) (product-with e (f1 ... fn) (g v) ...))))

(kit's `define-updater` would say that in one line, but on Fixpt 7d5ab26d a
module file can't use it: docs/requests/fixpt-macro-imports-2.md.) Each
type's updater is defined only where its sites save more than it costs, and
a file is changed only if it is shorter for it, the import counted.
Without `--write`, says what it would do.
"""
import sys, os, re, glob
sys.path.insert(0, os.path.dirname(__file__))
from sx import Src, is_list, head, walk

HEIST = os.path.normpath(os.path.join(os.path.dirname(__file__), '..', '..'))
IMPORT = ('(hide (define kit-records (load-module "{path}"))\n'
          '      (import-with-syntax kit-records (only product-with)))\n')
UPDATER = ('(define-syntax {name} (macro (_ expr (label expr) ...) expr)\n'
           '  (syntax-rules ((_ e (g v) ...) (product-with e ({fields}) (g v) ...))))\n')


def atom(n):
    return n[3] if n[0] == 'atom' else None


def types():
    """Each `productof` type's fields, in order, to the first type's name."""
    out = {}
    for f in sorted(glob.glob(os.path.join(HEIST, '*', '*.fx'))):
        rel = os.path.relpath(f, HEIST)
        if rel.startswith(('fixpt/', 'docs/')):
            continue
        src = Src(open(f).read())
        for n in (m for form in src.forms for m in walk(form)):
            if not (is_list(n) and head(n) == 'define-type' and len(n[3]) == 3):
                continue
            name, body = n[3][1], n[3][2]
            name = atom(name) if name[0] == 'atom' else (atom(name[3][0]) if is_list(name) and name[3] else None)
            if not (name and is_list(body) and head(body) == 'productof'):
                continue
            fs = []
            for fld in body[3][1:]:
                if not (is_list(fld) and len(fld[3]) == 2 and atom(fld[3][0])):
                    break
                fs.append(atom(fld[3][0]))
            else:
                out.setdefault(tuple(fs), name)
    return out


def sites(src, known):
    """Each site: (node, type's fields, type's name, x, the changed fields' nodes)."""
    found = []
    for form in src.forms:
        if head(form) == 'define-syntax':
            continue
        for n in walk(form):
            if not (is_list(n) and head(n) == 'product' and len(n[3]) > 1):
                continue
            kids = n[3][1:]
            if not all(is_list(k) and len(k[3]) == 2 and atom(k[3][0]) for k in kids):
                continue
            fs = tuple(atom(k[3][0]) for k in kids)
            if fs not in known:
                continue
            copied = {}
            for k in kids:
                v = k[3][1]
                if is_list(v) and head(v) == 'extract' and len(v[3]) == 3 and atom(v[3][1]) and atom(v[3][2]) == atom(k[3][0]):
                    copied.setdefault(atom(v[3][1]), []).append(k)
            if not copied:
                continue
            x, ks = max(copied.items(), key=lambda kv: len(kv[1]))
            changed = [k for k in kids if k not in ks]
            found.append((n, fs, known[fs], x, changed))
    return found


def site_text(src, s, name):
    """The site as `(name x (g v) ...)`: the changed fields' text as written,
    with what was between them, the copied ones and the space before each
    dropped."""
    n, fs, tname, x, changed = s
    t = src.text
    kids = n[3][1:]
    out = f'({name} {x}'
    prev = None
    for k in kids:
        if k in changed:
            gap = t[prev[2]:k[1]] if prev is not None and prev in changed else ' '
            out += gap + t[k[1]:k[2]]
        prev = k
    # Lines after the first move as the head's length changed: `(product `
    # became `(name x `.
    delta = len(f'({name} {x} ') - len('(product ')
    lines = (out + ')').split('\n')
    for i in range(1, len(lines)):
        ind = len(lines[i]) - len(lines[i].lstrip(' '))
        lines[i] = ' ' * max(0, ind + delta) + lines[i][ind:]
    return '\n'.join(lines)


def plan(path, text, known):
    src = Src(text)
    by_type = {}
    for s in sites(src, known):
        by_type.setdefault(s[1], []).append(s)
    chosen = {}
    for fs, ss in by_type.items():
        name = ss[0][2] + '-but'
        if re.search(r'[\s(]' + re.escape(name) + r'[\s)]', text):
            continue  # the name is taken
        saved = sum((s[0][2] - s[0][1]) - len(site_text(src, s, name)) for s in ss)
        cost = len(UPDATER.format(name=name, fields=' '.join(fs)))
        if saved > cost:
            chosen[fs] = (name, ss, saved - cost)
    return src, chosen


def rewrite(path, text, src, chosen):
    edits = []
    for fs, (name, ss, _) in chosen.items():
        for s in ss:
            edits.append((s[0][1], s[0][2], site_text(src, s, name)))
    edits.sort(reverse=True)
    for a, b, new in edits:
        text = text[:a] + new + text[b:]
    rel = os.path.relpath(os.path.join(HEIST, 'kit', 'records.fx'), os.path.dirname(os.path.abspath(path)))
    block = IMPORT.format(path=rel) + ''.join(
        UPDATER.format(name=name, fields=' '.join(fs)) for fs, (name, _, _) in sorted(chosen.items(), key=lambda kv: kv[1][0]))
    # After the file's import of kit's macros, else after its module-parameters,
    # else before its first definition.
    s2 = Src(text)
    at = None
    for f in s2.forms:
        if head(f) == 'hide' and 'kit-macros' in text[f[1]:f[2]]:
            at = f[2] + 1
    if at is None:
        for f in s2.forms:
            if head(f) == 'module-parameters':
                at = f[2] + 1
    if at is None:
        at = next(f[1] for f in s2.forms if is_list(f))
        block += '\n'
    return text[:at] + block + text[at:]


def main(argv):
    write = '--write' in argv
    least = int(argv[argv.index('--min') + 1]) if '--min' in argv else 200
    argv = [a for i, a in enumerate(argv) if a != '--min' and not (i and argv[i - 1] == '--min')]
    known = types()
    total = 0
    for f in [a for a in argv if not a.startswith('--')]:
        text = open(f).read()
        src, chosen = plan(f, text, known)
        if not chosen:
            continue
        new = rewrite(f, text, src, chosen)
        Src(new)  # still reads
        d = len(text) - len(new)
        if d < least:
            print(f'{f:28} unchanged: it would save {d} (< {least})')
            continue
        total += d
        print(f'{f:28} {len(text):7} -> {len(new):7} ({-d:+6})  ' +
              ', '.join(f'{name} {len(ss)}' for _, (name, ss, _) in sorted(chosen.items(), key=lambda kv: kv[1][0])))
        if write:
            open(f, 'w').write(new)
    print(f'saved {total}')


if __name__ == '__main__':
    main(sys.argv[1:])
