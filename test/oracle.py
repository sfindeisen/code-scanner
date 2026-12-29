#!/usr/bin/python3
"""Compare our Python parser with CPython's on real code.

usage: oracle.py DUMP_AST DIR...

DUMP_AST is the dump-ast program. Both parsers read every .py file below the
directories; the trees, line numbers included, must be the same. Files that this
Python rejects are skipped, since there is no tree to compare with.
"""

import ast
import re
import subprocess
import sys
import unicodedata
import warnings
from pathlib import Path

ESCAPED = re.compile(r"\\([0-9a-f]{1,6});")
NAMED_CHARACTER = re.compile(r"\\N\{[-A-Za-z0-9 ]{1,100}\}")
BATCH = 200     # files per run of dump-ast, to limit memory

OPERATORS = {
    ast.Add: "+", ast.Sub: "-", ast.Mult: "*", ast.Div: "/", ast.FloorDiv: "//", ast.Mod: "%",
    ast.MatMult: "@", ast.Pow: "**", ast.LShift: "<<", ast.RShift: ">>", ast.BitOr: "|",
    ast.BitAnd: "&", ast.BitXor: "^", ast.UAdd: "+", ast.USub: "-", ast.Invert: "~",
    ast.Not: "not", ast.And: "and", ast.Or: "or", ast.Eq: "==", ast.NotEq: "!=", ast.Lt: "<",
    ast.LtE: "<=", ast.Gt: ">", ast.GtE: ">=", ast.Is: "is", ast.IsNot: "is not", ast.In: "in",
    ast.NotIn: "not in"}
RENAMED = {
    "GeneratorExp": "Generator", "UnaryOp": "Unary", "BinOp": "Binary", "BoolOp": "Boolean",
    "IfExp": "Conditional", "NamedExpr": "Walrus", "JoinedStr": "Format"}


def node(name, *fields):
    return "(" + " ".join([name, *map(str, fields)]) + ")"


def many(convert, items):
    return "[" + "".join(convert(item) + " " for item in items) + "]"


def optional(convert, item):
    return "-" if item is None else convert(item)


def text(value):
    # Our strings hold U+FFFD in place of surrogates, which are not characters.
    return '"' + "".join(
        c if " " <= c <= "~" and c not in '"\\'
        else f"\\{0xfffd if 0xd800 <= ord(c) < 0xe000 else ord(c):x};" for c in value) + '"'


def operator(op):
    return text(OPERATORS[type(op)])


def expr(e):
    name = RENAMED.get(type(e).__name__, type(e).__name__)

    def at(*fields, name=name):
        return node(name, e.lineno, *fields)

    match e:
        case ast.Constant(value=str(value)):
            return at(text(value), name="Str")
        case ast.Constant(value=bytes(value)):
            return at(text(value.decode("latin-1")), name="Bytes")
        case ast.Constant():
            if e.value in (None, ...) or isinstance(e.value, bool):
                return at(text("..." if e.value is ... else str(e.value)))
            return at(name="Number")
        case ast.Name():
            return at(text(e.id))
        case ast.JoinedStr():
            return at(pieces(e))
        case ast.Attribute():
            return at(expr(e.value), text(e.attr))
        case ast.Subscript():
            return at(expr(e.value), expr(e.slice))
        case ast.Slice():
            return at(*(optional(expr, bound) for bound in (e.lower, e.upper, e.step)))
        case ast.Call():
            return at(expr(e.func), arguments(e.args, e.keywords))
        case ast.List() | ast.Tuple() | ast.Set():
            return at(many(expr, e.elts))
        case ast.Dict():
            return at(many(lambda pair: node("", optional(expr, pair[0]), expr(pair[1])),
                           zip(e.keys, e.values, strict=True)))
        case ast.ListComp() | ast.SetComp() | ast.GeneratorExp():
            return at(expr(e.elt), many(clause, e.generators))
        case ast.DictComp():
            return at(expr(e.key), expr(e.value), many(clause, e.generators))
        case ast.Lambda():
            return at(parameters(e.args), expr(e.body))
        case ast.UnaryOp():
            return at(operator(e.op), expr(e.operand))
        case ast.BinOp():
            return at(expr(e.left), operator(e.op), expr(e.right))
        case ast.BoolOp():
            return at(operator(e.op), many(expr, e.values))
        case ast.Compare():
            return at(expr(e.left), many(lambda pair: node("", operator(pair[0]), expr(pair[1])),
                                         zip(e.ops, e.comparators, strict=True)))
        case ast.IfExp():
            return at(expr(e.test), expr(e.body), expr(e.orelse))
        case ast.NamedExpr():
            return at(text(e.target.id), expr(e.value))
        case ast.Yield():
            return at(optional(expr, e.value))
        case ast.Starred() | ast.Await() | ast.YieldFrom():
            return at(expr(e.value))
    raise TypeError(e)


def pieces(joined):
    return many(lambda p: text(p.value) if isinstance(p, ast.Constant) else node(
        "Field", expr(p.value), "-" if p.conversion == -1 else chr(p.conversion),
        optional(pieces, p.format_spec)), joined.values)


def arguments(args, keywords):
    found = [(a.lineno, a.col_offset, expr(a)) for a in args]
    found += [(k.lineno, k.col_offset, node("Named", text(k.arg), expr(k.value)) if k.arg
               else node("Unpacked", expr(k.value))) for k in keywords]
    return many(lambda item: item[2], sorted(found))


def clause(c):
    return node("Clause", c.is_async, expr(c.target), expr(c.iter), many(expr, c.ifs))


def parameters(a):
    regular = a.posonlyargs + a.args
    defaults = [None] * (len(regular) - len(a.defaults)) + a.defaults
    kinds = ["PositionalOnly"] * len(a.posonlyargs) + ["Regular"] * len(a.args)
    found = list(zip(kinds, regular, defaults, strict=True))
    found += [("Variadic", a.vararg, None)] if a.vararg else []
    found += [("KeywordOnly", *pair) for pair in zip(a.kwonlyargs, a.kw_defaults, strict=True)]
    found += [("VariadicKeyword", a.kwarg, None)] if a.kwarg else []
    return many(lambda p: node(p[0], text(p[1].arg), optional(expr, p[1].annotation),
                               optional(expr, p[2])), found)


def type_parameters(s):
    stars = {"TypeVar": "", "TypeVarTuple": "*", "ParamSpec": "**"}
    return many(lambda p: node("TypeParameter", text(stars[type(p).__name__]), text(p.name),
                               optional(expr, getattr(p, "bound", None)),
                               optional(expr, getattr(p, "default_value", None))),
                getattr(s, "type_params", []))


def alias(a):
    return node("", text(a.name), optional(text, a.asname))


def block(body):
    return many(stmt, body)


def stmt(s):
    def at(name, *fields):
        return node(name, s.lineno, *fields)

    match s:
        case ast.FunctionDef() | ast.AsyncFunctionDef():
            return at("Function", int(isinstance(s, ast.AsyncFunctionDef)),
                      many(expr, s.decorator_list), text(s.name), type_parameters(s),
                      parameters(s.args), optional(expr, s.returns), block(s.body))
        case ast.ClassDef():
            return at("Class", many(expr, s.decorator_list), text(s.name), type_parameters(s),
                      arguments(s.bases, s.keywords), block(s.body))
        case ast.Return():
            return at("Return", optional(expr, s.value))
        case ast.Delete():
            return at("Delete", many(expr, s.targets))
        case ast.Assign():
            return at("Assign", many(expr, s.targets), expr(s.value))
        case ast.AugAssign():
            return at("AugmentedAssign", expr(s.target), operator(s.op), expr(s.value))
        case ast.AnnAssign():
            return at("AnnotatedAssign", expr(s.target), expr(s.annotation),
                      optional(expr, s.value))
        case ast.For() | ast.AsyncFor():
            return at("For", int(isinstance(s, ast.AsyncFor)), expr(s.target), expr(s.iter),
                      block(s.body), block(s.orelse))
        case ast.While():
            return at("While", expr(s.test), block(s.body), block(s.orelse))
        case ast.If():
            return at("If", expr(s.test), block(s.body), block(s.orelse))
        case ast.With() | ast.AsyncWith():
            return at("With", int(isinstance(s, ast.AsyncWith)),
                      many(lambda i: node("", expr(i.context_expr),
                                          optional(expr, i.optional_vars)), s.items),
                      block(s.body))
        case ast.Match():
            return at("Match", expr(s.subject),
                      many(lambda c: node("", pattern(c.pattern), optional(expr, c.guard),
                                          block(c.body)), s.cases))
        case ast.Raise():
            return at("Raise", optional(expr, s.exc), optional(expr, s.cause))
        case ast.Assert():
            return at("Assert", expr(s.test), optional(expr, s.msg))
        case ast.Import():
            return at("Import", many(alias, s.names))
        case ast.ImportFrom():
            return at("ImportFrom", s.level, text(s.module or ""), many(alias, s.names))
        case ast.Global() | ast.Nonlocal():
            return at("Declare", text(type(s).__name__.lower()), many(text, s.names))
        case ast.Expr():
            return at("Expr", expr(s.value))
        case ast.Pass() | ast.Break() | ast.Continue():
            return at("Keyword", text(type(s).__name__.lower()))
    if type(s).__name__ in {"Try", "TryStar"}:      # TryStar is new in Python 3.11
        return at("Try", block(s.body),
                  many(lambda h: node("Handler", h.lineno, optional(expr, h.type),
                                      optional(text, h.name), block(h.body)), s.handlers),
                  block(s.orelse), block(s.finalbody))
    if type(s).__name__ == "TypeAlias":             # new in Python 3.12
        return at("TypeAlias", text(s.name.id), type_parameters(s), expr(s.value))
    raise TypeError(s)


def pattern(p):
    match p:
        case ast.MatchValue():
            return node("Value", expr(p.value))
        case ast.MatchSingleton():
            return node("Value", node("Constant", p.lineno, text(str(p.value))))
        case ast.MatchSequence():
            return node("Sequence", many(pattern, p.patterns))
        case ast.MatchMapping():
            return node("Mapping", many(lambda e: node("", expr(e[0]), pattern(e[1])),
                                        zip(p.keys, p.patterns, strict=True)),
                        optional(text, p.rest))
        case ast.MatchClass():
            return node("ClassOf", expr(p.cls), many(pattern, p.patterns),
                        many(lambda e: node("", text(e[0]), pattern(e[1])),
                             zip(p.kwd_attrs, p.kwd_patterns, strict=True)))
        case ast.MatchStar():
            return node("Star", optional(text, p.name))
        case ast.MatchAs():
            return node("As", optional(pattern, p.pattern), optional(text, p.name))
        case ast.MatchOr():
            return node("Or", many(pattern, p.patterns))
    raise TypeError(p)


def reference(path):
    """Return CPython's tree in dump-ast's notation, or None if there is none to compare."""
    data = path.read_bytes()
    try:
        source = data.decode("utf-8-sig")       # dump-ast reads nothing else
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            # Our parser does not know the names of characters.
            return block(ast.parse(NAMED_CHARACTER.sub(r"\\ufffd", source)).body)
    except (SyntaxError, ValueError, RecursionError, MemoryError):
        return None


def normalized(tree):
    """Decode a tree's escapes and normalize it like Python normalizes names."""
    decoded = ESCAPED.sub(lambda m: chr(int(m[1], 16)), tree)
    # What is left of \\N{...} was in a raw string.
    return unicodedata.normalize("NFKC", NAMED_CHARACTER.sub("\\\\ufffd", decoded))


def compare(program, paths):
    """Return the numbers of files compared and of those with different trees."""
    expected = [(path, tree) for path in paths if (tree := reference(path)) is not None]
    result = subprocess.run([program], input="".join(f"{path}\n" for path, _ in expected),
                            capture_output=True, encoding="utf-8", check=True)
    different = 0
    for (path, want), got in zip(expected, result.stdout.splitlines(), strict=True):
        # The scanner reports names that Python normalizes; the parser leaves them alone.
        if want != got and normalized(want) != normalized(got):
            different += 1
            at = next((i for i, (a, b) in enumerate(zip(want, got, strict=False)) if a != b), 0)
            excerpt = slice(max(0, at - 60), at + 60)
            print(f"{path}\n  CPython: {want[excerpt]}\n  ours:    {got[excerpt]}")
    return len(expected), different


def main(program, *directories):
    sys.setrecursionlimit(20_000)
    paths = [p for d in directories for p in sorted(Path(d).rglob("*.py")) if p.is_file()]
    compared = different = 0
    for start in range(0, len(paths), BATCH):
        counts = compare(program, paths[start:start + BATCH])
        compared += counts[0]
        different += counts[1]
    print(f"{compared} files compared, {different} different, {len(paths) - compared} skipped")
    return bool(different) or not compared


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:]))
