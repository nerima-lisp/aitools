import pathlib
import shutil
import sys

root = pathlib.Path(sys.argv[1])
DOC = "packages/feature/edit/src/domain/document.lisp"
RX = "packages/feature/edit/src/domain/regex.lisp"


def between(text, start, end):
    i = text.index(start)
    return i, text.index(end, i)


def make(name, path, fn):
    tree = root / name
    shutil.copytree(root / "head", tree)
    head = (root / "head" / path).read_text()
    base = (root / "base" / path).read_text()
    new = fn(head, base)
    assert new != head, name
    (tree / path).write_text(new)
    print("MUTANT", name)


def revert(start, end):
    def fn(head, base):
        i, j = between(head, start, end)
        k, l = between(base, start, end)
        return head[:i] + base[k:l] + head[j:]
    return fn


def swap(old, new):
    def fn(head, _base):
        assert head.count(old) == 1, old
        return head.replace(old, new)
    return fn


make("m-split", DOC, revert("(defun %split-text", "(defun %dominant-eol"))
make("m-render", DOC, revert("(defun render-document", "(defun content-lines"))
make("m-splice", RX, revert("(defun %replace-span", "(defun %replace-document-multiline"))
make("m-nocheck", RX, swap("do (check-type gap unsigned-byte)\n             (replace", "do (replace"))
make("b-split", DOC, swap("(push (if (zerop start)", "(push (if t"))
make("b-bom", DOC, swap("    (replace octets +utf8-bom+ :end1 offset)\n", ""))
make("b-tail", RX, swap("    (replace result text :start1 target :start2 source)))", "    result))"))
