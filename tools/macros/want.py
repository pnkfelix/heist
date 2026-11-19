"""s7st's tag checks rewritten with `want` (s7st/prims.fx; docs/macros.md,
"s7st's `want`"; docs/survey-modules-macros.md, X3).

  want.py [--write] FILE...

  (tagcase e (tag x body) (else y (s7-wrong who what y)))
becomes
  (want who tag x e what body)

where `e`, `who` and `what` are each on one line and nothing between the
parts is a comment. A site on one line stays on one; else `body` goes on
the next line, two columns in from `(want`, its lines moved with it.
Without `--write`, says what it would do.
"""
import sys, os
sys.path.insert(0, os.path.dirname(__file__))
from sx import Src, is_list, head


def atom(n):
    return n[3] if n[0] == 'atom' else None


class File:
    def __init__(self, text):
        self.text = text
        self.src = Src(text)
        self.count = 0

    def t(self, n):
        return self.text[n[1]:n[2]]

    def col(self, pos):
        return pos - (self.text.rfind('\n', 0, pos) + 1)

    def clean(self, a, b):
        return self.text[a:b].strip() == ''

    def site(self, n):
        if not (is_list(n) and head(n) == 'tagcase' and len(n[3]) == 4):
            return None
        e, arm, el = n[3][1:]
        if not (is_list(arm) and len(arm[3]) == 3 and atom(arm[3][0]) and atom(arm[3][1])):
            return None
        if not (is_list(el) and len(el[3]) == 3 and atom(el[3][0]) == 'else' and atom(el[3][1])):
            return None
        w = el[3][2]
        if not (is_list(w) and head(w) == 's7-wrong' and len(w[3]) == 4 and atom(w[3][3]) == atom(el[3][1])):
            return None
        who, what = w[3][1], w[3][2]
        if any('\n' in self.t(p) for p in (e, who, what)):
            return None
        tag, x, body = arm[3]
        # No comment anywhere but inside the body.
        if not (self.clean(n[3][0][2], e[1]) and self.clean(e[2], arm[1]) and self.clean(arm[1] + 1, tag[1])
                and self.clean(tag[2], x[1]) and self.clean(x[2], body[1]) and self.clean(body[2], arm[2] - 1)
                and self.clean(arm[2], el[1]) and ';' not in self.t(el) and self.clean(el[2], n[2] - 1)):
            return None
        return who, tag, x, e, what, body

    def render(self, n):
        s = self.site(n)
        if s:
            who, tag, x, e, what, body = s
            self.count += 1
            head_ = f'(want {self.t(who)} {atom(tag)} {atom(x)} {self.t(e)} {self.t(what)}'
            b = self.render(body)
            if '\n' not in self.t(n):
                return f'{head_} {b})'
            new_col = self.col(n[1]) + 2
            return f'{head_}\n{" " * new_col}{shift(b, new_col - self.col(body[1]))})'
        if not is_list(n):
            return self.t(n)
        out, at = '', n[1]
        for k in n[3]:
            out += self.text[at:k[1]] + self.render(k)
            at = k[2]
        return out + self.text[at:n[2]]


def shift(s, delta):
    lines = s.split('\n')
    for i in range(1, len(lines)):
        ind = len(lines[i]) - len(lines[i].lstrip(' '))
        if lines[i].strip():
            lines[i] = ' ' * max(0, ind + delta) + lines[i][ind:]
    return '\n'.join(lines)


def main(argv):
    write = '--write' in argv
    total = 0
    for f in [a for a in argv if not a.startswith('--')]:
        text = open(f).read()
        fl = File(text)
        out, at = '', 0
        for form in fl.src.forms:
            if head(form) == 'define-syntax':
                continue
            out += text[at:form[1]] + fl.render(form)
            at = form[2]
        out += text[at:]
        if out == text:
            continue
        Src(out)  # still reads
        d = len(text) - len(out)
        total += d
        print(f'{f:24} {len(text):7} -> {len(out):7} ({-d:+6})  want {fl.count}')
        if write:
            open(f, 'w').write(out)
    print(f'saved {total}')


if __name__ == '__main__':
    main(sys.argv[1:])
