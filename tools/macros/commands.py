"""The editor's commands rewritten with the macros that editor/frame.fx
and editor/buffer.fx define (docs/macros.md, "The editor's commands";
docs/survey-modules-macros.md, X2).

  commands.py [--write] FILE...

A frame command
  (define* name (subr pure (T ...) frame-action)
    (lambda (x ...)
      (lambda ((fr (actor frame)) (f frame))
        body)))
becomes
  (define-frame-command (name (x T) ...) (fr f)
    body)
and any other `(lambda ((fr (actor frame)) (f frame)) body)` becomes
`(frame-lambda (fr f) body)`, whatever `fr` and `f` are called. A buffer
command, the same of result `command` with `(lambda ((b buffer)) body)`
inside, becomes `(define-buffer-command (name (x T) ...) (b) body)`; of
result `(msg buffer)`, `define-buffer-msg`. Only where the lambdas have one
body form and no comment is dropped. Each file but the defining one then
imports the macros it uses from its module parameter (`m-frame`,
`m-buffer`), in a `hide`. Without `--write`, says what it would do.
"""
import sys, os, re
sys.path.insert(0, os.path.dirname(__file__))
from sx import Src, is_list, head



# Fixpt refuses a macro use with an FX-26 keyword alone as one of its parts
# (docs/macros.md, "What is not rewritten"): a parameter named `self`.
_top = open(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..', 'fixpt/crates/fixpt-fx26/src/top.rs')).read()
_kw = _top[_top.index('pub const KEYWORDS'):]
KEYWORDS = set(re.findall(r'"([^"]+)"', _kw[:_kw.index('];')])) | {'define-syntax', 'define-syntax-rec'}


def atom(n):
    return n[3] if n[0] == 'atom' else None


def kids(n):
    return n[3]


class File:
    def __init__(self, text):
        self.text = text
        self.src = Src(text)
        self.used = set()
        self.counts = {'define-frame-command': 0, 'frame-lambda': 0, 'define-buffer-command': 0, 'define-buffer-msg': 0}

    def col(self, pos):
        return pos - (self.text.rfind('\n', 0, pos) + 1)

    def line_indent(self, pos):
        ls = self.text.rfind('\n', 0, pos) + 1
        return len(self.text[ls:]) - len(self.text[ls:].lstrip(' '))

    def clean(self, a, b):
        """Only whitespace (no comment) between a and b."""
        return self.text[a:b].strip() == ''

    def frame_lambda(self, n):
        """(fr, f, body) if n is `(lambda ((fr (actor frame)) (f frame)) body)`."""
        if not (is_list(n) and head(n) == 'lambda' and len(kids(n)) == 3):
            return None
        ps, body = kids(n)[1], kids(n)[2]
        if not (is_list(ps) and len(kids(ps)) == 2):
            return None
        a, b = kids(ps)
        if not (is_list(a) and len(kids(a)) == 2 and atom(kids(a)[0])
                and self.text[kids(a)[1][1]:kids(a)[1][2]] == '(actor frame)'):
            return None
        if not (is_list(b) and len(kids(b)) == 2 and atom(kids(b)[0]) and atom(kids(b)[1]) == 'frame'):
            return None
        if not self.clean(ps[2], body[1]) or not self.clean(body[2], n[2] - 1):
            return None
        return atom(kids(a)[0]), atom(kids(b)[0]), body

    def buffer_lambda(self, n):
        """(b, body) if n is `(lambda ((b buffer)) body)`."""
        if not (is_list(n) and head(n) == 'lambda' and len(kids(n)) == 3):
            return None
        ps, body = kids(n)[1], kids(n)[2]
        if not (is_list(ps) and len(kids(ps)) == 1):
            return None
        a = kids(ps)[0]
        if not (is_list(a) and len(kids(a)) == 2 and atom(kids(a)[0]) and atom(kids(a)[1]) == 'buffer'):
            return None
        if not self.clean(ps[2], body[1]) or not self.clean(body[2], n[2] - 1):
            return None
        return atom(kids(a)[0]), body

    def command(self, n):
        """(macro, name, [(x, T text)], binders, body) if n is a command."""
        if not (is_list(n) and head(n) == 'define*' and len(kids(n)) == 4):
            return None
        name, sig, lam = kids(n)[1:]
        if not (atom(name) and is_list(sig) and len(kids(sig)) == 4 and atom(kids(sig)[0]) == 'subr'
                and atom(kids(sig)[1]) == 'pure' and is_list(kids(sig)[2])):
            return None
        result = self.text[kids(sig)[3][1]:kids(sig)[3][2]]
        macro = {'frame-action': 'define-frame-command', 'command': 'define-buffer-command',
                 '(msg buffer)': 'define-buffer-msg'}.get(result)
        if not macro:
            return None
        ts = kids(kids(sig)[2])
        if not (is_list(lam) and head(lam) == 'lambda' and len(kids(lam)) == 3 and is_list(kids(lam)[1])):
            return None
        xs = kids(kids(lam)[1])
        if len(xs) != len(ts) or not all(atom(x) for x in xs):
            return None
        if macro == 'define-frame-command':
            inner = self.frame_lambda(kids(lam)[2])
            if not inner:
                return None
            binders, body = inner[:2], inner[2]
        else:
            inner = self.buffer_lambda(kids(lam)[2])
            if not inner:
                return None
            binders, body = inner[:1], inner[1]
        if not (self.clean(name[2], sig[1]) and self.clean(sig[2], lam[1])
                and self.clean(kids(lam)[1][2], kids(lam)[2][1]) and self.clean(kids(lam)[2][2], lam[2] - 1)
                and self.clean(lam[2], n[2] - 1)):
            return None
        if any(v in KEYWORDS for v in [atom(name), *binders, *(atom(x) for x in xs)]):
            return None
        return macro, atom(name), [(atom(x), self.text[t[1]:t[2]]) for x, t in zip(xs, ts)], binders, body

    def render(self, n):
        c = self.command(n)
        if c:
            macro, name, args, binders, body = c
            self.counts[macro] += 1
            self.used.add(macro)
            new_col = self.line_indent(n[1]) + 2
            delta = new_col - self.col(body[1])
            b = shift(self.render(body), delta, 0)
            sig = ' '.join([name] + [f'({x} {t})' for x, t in args])
            return f'({macro} ({sig}) ({" ".join(binders)})\n{" " * new_col}{b})'
        fl = self.frame_lambda(n)
        if fl:
            fr, f, body = fl
            if fr in KEYWORDS or f in KEYWORDS:
                return self.plain(n)
            self.counts['frame-lambda'] += 1
            self.used.add('frame-lambda')
            new_head = f'(frame-lambda ({fr} {f}) '
            gap = self.text[n[1]:body[1]]
            b = self.render(body)
            if '\n' in gap:  # the body on a line of its own: nothing moves
                return f'(frame-lambda ({fr} {f})' + gap[gap.index('\n'):] + b + ')'
            delta = len(new_head) - len(gap)
            return new_head + shift(b, delta, self.col(body[1])) + ')'
        return self.plain(n)

    def plain(self, n):
        if not is_list(n):
            return self.text[n[1]:n[2]]
        out, at = '', n[1]
        for k in kids(n):
            out += self.text[at:k[1]] + self.render(k)
            at = k[2]
        return out + self.text[at:n[2]]


def shift(s, delta, least):
    """Lines of s after its first, those indented at least `least`, moved
    by delta columns."""
    lines = s.split('\n')
    for i in range(1, len(lines)):
        ind = len(lines[i]) - len(lines[i].lstrip(' '))
        if lines[i].strip() and ind >= least:
            lines[i] = ' ' * max(0, ind + delta) + lines[i][ind:]
    return '\n'.join(lines)


DEFINED_IN = {'define-frame-command': 'frame', 'frame-lambda': 'frame',
              'define-buffer-command': 'buffer', 'define-buffer-msg': 'buffer'}


def rewrite(path, text):
    fl = File(text)
    out, at = '', 0
    me = os.path.basename(path)[:-3]
    for form in fl.src.forms:
        if me in ('frame', 'buffer') and head(form) == 'define-syntax':
            continue
        out += text[at:form[1]] + fl.render(form)
        at = form[2]
    out += text[at:]
    # A file whose own macros later files import can't itself import from a
    # module parameter (docs/requests/fixpt-macro-imports-2.md, item 4), so
    # frame.fx keeps its buffer commands as they are.
    if me == 'frame' and any(DEFINED_IN[n] == 'buffer' for n in fl.used):
        return text, {}
    m = re.search(r'\(module-parameters [^\n]*(?:\n[ ]+[^\n]*)*\n', out)
    lines = ''
    for mod in ('buffer', 'frame'):
        names = sorted(n for n in fl.used if DEFINED_IN[n] == mod)
        if not names or mod == me:
            continue
        if not m or f'm-{mod} ' not in m.group(0):
            return text, {}
        lines += f'(hide (import-with-syntax m-{mod} (only {" ".join(names)})))\n'
    if lines:
        out = out[:m.end()] + lines + out[m.end():]
    Src(out)  # still reads
    return out, fl.counts


def main(argv):
    write = '--write' in argv
    total = 0
    for f in [a for a in argv if not a.startswith('--')]:
        text = open(f).read()
        new, counts = rewrite(f, text)
        if new == text:
            continue
        d = len(text) - len(new)
        total += d
        print(f'{f:24} {len(text):7} -> {len(new):7} ({-d:+6})  ' +
              ', '.join(f'{k} {v}' for k, v in counts.items()))
        if write:
            open(f, 'w').write(new)
    print(f'saved {total}')


if __name__ == '__main__':
    main(sys.argv[1:])
