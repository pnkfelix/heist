"""The editor's frame commands rewritten with `define-frame-command` and
`frame-lambda`, which editor/frame.fx defines (docs/macros.md, "The
editor's frame commands"; docs/survey-modules-macros.md, X2).

  frame_commands.py [--write] FILE...

A command
  (define* name (subr pure (T ...) frame-action)
    (lambda (x ...)
      (lambda ((fr (actor frame)) (f frame))
        body)))
becomes
  (define-frame-command (name (x T) ...) (fr f)
    body)
and any other `(lambda ((fr (actor frame)) (f frame)) body)` becomes
`(frame-lambda (fr f) body)`, whatever `fr` and `f` are called. Only where
the lambdas have one body form and no comment is dropped. A file other than
frame.fx then imports the macros it uses from its module parameter `m-frame`,
in a `hide`. Without `--write`, says what it would do.
"""
import sys, os, re
sys.path.insert(0, os.path.dirname(__file__))
from sx import Src, is_list, head



def atom(n):
    return n[3] if n[0] == 'atom' else None


def kids(n):
    return n[3]


class File:
    def __init__(self, text):
        self.text = text
        self.src = Src(text)
        self.used = set()
        self.counts = {'define-frame-command': 0, 'frame-lambda': 0}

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

    def command(self, n):
        """(name, [(x, T text)], fr, f, body) if n is a frame command."""
        if not (is_list(n) and head(n) == 'define*' and len(kids(n)) == 4):
            return None
        name, sig, lam = kids(n)[1:]
        if not (atom(name) and is_list(sig) and len(kids(sig)) == 4 and atom(kids(sig)[0]) == 'subr'
                and atom(kids(sig)[1]) == 'pure' and atom(kids(sig)[3]) == 'frame-action'
                and is_list(kids(sig)[2])):
            return None
        ts = kids(kids(sig)[2])
        if not (is_list(lam) and head(lam) == 'lambda' and len(kids(lam)) == 3 and is_list(kids(lam)[1])):
            return None
        xs = kids(kids(lam)[1])
        if len(xs) != len(ts) or not all(atom(x) for x in xs):
            return None
        inner = self.frame_lambda(kids(lam)[2])
        if not inner:
            return None
        if not (self.clean(name[2], sig[1]) and self.clean(sig[2], lam[1])
                and self.clean(kids(lam)[1][2], kids(lam)[2][1]) and self.clean(kids(lam)[2][2], lam[2] - 1)
                and self.clean(lam[2], n[2] - 1)):
            return None
        fr, f, body = inner
        return atom(name), [(atom(x), self.text[t[1]:t[2]]) for x, t in zip(xs, ts)], fr, f, body

    def render(self, n):
        c = self.command(n)
        if c:
            name, args, fr, f, body = c
            self.counts['define-frame-command'] += 1
            self.used.add('define-frame-command')
            new_col = self.line_indent(n[1]) + 2
            delta = new_col - self.col(body[1])
            b = shift(self.render(body), delta, 0)
            sig = ' '.join([name] + [f'({x} {t})' for x, t in args])
            return f'(define-frame-command ({sig}) ({fr} {f})\n{" " * new_col}{b})'
        fl = self.frame_lambda(n)
        if fl:
            fr, f, body = fl
            self.counts['frame-lambda'] += 1
            self.used.add('frame-lambda')
            new_head = f'(frame-lambda ({fr} {f}) '
            gap = self.text[n[1]:body[1]]
            b = self.render(body)
            if '\n' in gap:  # the body on a line of its own: nothing moves
                return f'(frame-lambda ({fr} {f})' + gap[gap.index('\n'):] + b + ')'
            delta = len(new_head) - len(gap)
            return new_head + shift(b, delta, self.col(body[1])) + ')'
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


def rewrite(path, text):
    fl = File(text)
    out, at = '', 0
    in_defs = os.path.basename(path) == 'frame.fx'
    for form in fl.src.forms:
        if in_defs and head(form) == 'define-syntax':
            continue
        out += text[at:form[1]] + fl.render(form)
        at = form[2]
    out += text[at:]
    if fl.used and not in_defs:
        names = ' '.join(sorted(fl.used))
        m = re.search(r'\(module-parameters [^\n]*(?:\n[ ]+[^\n]*)*\n', out)
        if not m or 'm-frame' not in m.group(0):
            return text, {}
        out = out[:m.end()] + f'(hide (import-with-syntax m-frame (only {names})))\n' + out[m.end():]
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
