"""Rules for Python code, found by parsing it. The code is never compiled or run."""

import ast
import builtins
import io
import json
import re
import tokenize
import warnings

from pyvet.project import INSTALL_SCRIPT
from pyvet.report import Finding, Severity
from pyvet.text import CONTENT_RULES, check_text, normalize_newlines

PYTHON_SHEBANG = re.compile(rb"^#![^\n]{0,200}\bpython")
USUAL_ENCODING = re.compile(r"^(?:utf-8(?:-sig)?|(?:us-)?ascii|(?:iso-8859-|cp125)[0-9]{1,2})$")
NOTEBOOK_COMMAND = re.compile(r"^([ \t]*)[%!]", re.MULTILINE)
ENCODED = re.compile(r"(?<![\w+/=\\-])[\w+/=\\-]{1000,}", re.ASCII)
MIN_WRAPPED_LINE = 40   # shorter lines are words, not wrapped base64

# What a function does, by dotted name; a name covers everything below it.
EXECUTE, IMPORT, PROCESS, NETWORK, DECODE, NATIVE, UNPICKLE = (
    "execute", "import", "process", "network", "decode", "native", "unpickle")
FUNCTIONS = {name: effect for effect, names in {
    EXECUTE: "exec eval compile types.FunctionType types.CodeType code.InteractiveInterpreter "
             "code.InteractiveConsole runpy",
    IMPORT: "__import__ importlib.import_module importlib.util.spec_from_file_location",
    PROCESS: "os.system os.popen os.execl os.execle os.execlp os.execlpe os.execv os.execve "
             "os.execvp os.execvpe os.spawnl os.spawnle os.spawnlp os.spawnlpe os.spawnv "
             "os.spawnve os.spawnvp os.spawnvpe os.posix_spawn os.posix_spawnp posix subprocess "
             "_posixsubprocess pty asyncio.create_subprocess_exec asyncio.create_subprocess_shell "
             "pexpect",
    NETWORK: "socket urllib.request http.client requests httpx aiohttp urllib3.request "
             "urllib3.PoolManager urllib3.ProxyManager urllib3.HTTPConnectionPool "
             "urllib3.HTTPSConnectionPool pycurl ftplib smtplib telnetlib paramiko websocket "
             "websockets asyncio.open_connection",
    DECODE: "base64 binascii codecs.decode bytes.fromhex bytearray.fromhex zlib gzip bz2 lzma "
            "marshal chr cryptography Crypto Cryptodome nacl",
    NATIVE: "ctypes cffi",
    UNPICKLE: "pickle.load pickle.loads pickle.Unpickler _pickle dill cloudpickle.load "
              "cloudpickle.loads joblib.load torch.load shelve yaml.load yaml.unsafe_load",
}.items() for name in names.split()}
MODULES = {name.rpartition(".")[0] for name in FUNCTIONS} | {"builtins"}
MODULES |= {name.partition(".")[0] for name in MODULES}
# Modules whose functions are looked up by a computed name only to hide which.
OBFUSCATION_TARGETS = {"builtins", "os", "posix", "subprocess"}

LOW_EFFECTS = {
    IMPORT: "imports a module chosen at run time",
    PROCESS: "starts other programs",
    NETWORK: "uses the network",
    NATIVE: "calls native code",
    UNPICKLE: "loads data that may run code",
}
OBFUSCATION = Severity.MEDIUM, "obfuscation", "hides which system function it uses"


def _effect(name):
    while name:
        if name in FUNCTIONS:
            return FUNCTIONS[name]
        name = name.rpartition(".")[0]
    return None


def _string(node):
    return node.value if isinstance(node, ast.Constant) and isinstance(node.value, str) else None


class Names:
    """Finds which known functions an expression may refer to.

    Scopes are ignored and every binding of a name is kept: guessing which one
    applies would let dead code such as "exec = print" hide a call.
    """

    def __init__(self, nodes):
        self._aliases = {}
        self._star_modules = set()
        for node in nodes:
            if isinstance(node, ast.Import):
                for alias in node.names:
                    target = alias.name if alias.asname else alias.name.partition(".")[0]
                    self._bind(alias.asname or target, target)
            elif isinstance(node, ast.ImportFrom) and not node.level:
                for alias in node.names:
                    if alias.name == "*":
                        self._bind_all(node.module)
                    else:
                        self._bind(alias.asname or alias.name, f"{node.module}.{alias.name}")
        for node in nodes:
            if isinstance(node, ast.Assign):
                for target in node.targets:
                    if isinstance(target, ast.Name):
                        for name in self.resolve(node.value):
                            self._bind(target.id, name)

    def _bind(self, name, target):
        target = target.removeprefix("builtins.")
        if _effect(target) or target in MODULES:
            self._aliases.setdefault(name, set()).add(target)

    def _bind_all(self, module):
        if _effect(module):
            self._star_modules.add(module)
        for name in FUNCTIONS:
            parent, _, function = name.rpartition(".")
            if parent == module:
                self._bind(function, name)

    def resolve(self, node):
        """Return the dotted names that node may stand for."""
        if isinstance(node, ast.Name):
            names = set(self._aliases.get(node.id, ()))
            if node.id == "__builtins__":
                names.add("builtins")
            elif hasattr(builtins, node.id):
                names.add(node.id)
            elif not names:     # may come from any "import *"
                names.update(f"{module}.{node.id}" for module in self._star_modules)
            return names
        if isinstance(node, ast.Attribute):
            return self._member(node.value, node.attr)
        if isinstance(node, ast.Call) and node.args:
            function = self.resolve(node.func)
            if function & {"__import__", "importlib.import_module"}:
                return {_string(node.args[0])} - {None}
            if "getattr" in function and len(node.args) > 1 and _string(node.args[1]):
                return self._member(node.args[0], _string(node.args[1]))
        return set()

    def _member(self, node, attribute):
        return {f"{name}.{attribute}".removeprefix("builtins.") for name in self.resolve(node)}

    def effects(self, node):
        return {_effect(name) for name in self.resolve(node)} - {None}


class Origins:
    """Finds which expressions carry decoded or downloaded data.

    Data is followed through assignments and function results, by name only.
    """

    def __init__(self, nodes, names):
        self._names = names
        self._tainted = {DECODE: set(), NETWORK: set()}
        users = {}
        for targets, value in self._flows(nodes):
            used, effects = self._scan(value)
            for effect in effects:
                self._tainted[effect] |= targets
            for name in used:
                users.setdefault(name, set()).update(targets)
        for tainted in self._tainted.values():
            pending = list(tainted)
            while pending:
                new = users.get(pending.pop(), set()) - tainted
                tainted |= new
                pending.extend(new)

    @staticmethod
    def _flows(nodes):
        for node in nodes:
            if isinstance(node, ast.Assign):
                targets, value = node.targets, node.value
            elif isinstance(node, (ast.AnnAssign, ast.AugAssign, ast.NamedExpr)) and node.value:
                targets, value = [node.target], node.value
            elif isinstance(node, (ast.For, ast.AsyncFor, ast.comprehension)):
                targets, value = [node.target], node.iter
            elif isinstance(node, ast.withitem) and node.optional_vars:
                targets, value = [node.optional_vars], node.context_expr
            elif isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                for child in ast.walk(node):
                    if isinstance(child, (ast.Return, ast.Yield)) and child.value:
                        yield {node.name}, child.value
                continue
            else:
                continue
            yield {n.id for t in targets for n in ast.walk(t) if isinstance(n, ast.Name)}, value

    def _scan(self, node):
        used, effects = set(), set()
        for child in ast.walk(node):
            if isinstance(child, ast.Name):
                used.add(child.id)
            effects |= self._names.effects(child) & {DECODE, NETWORK}
        return used, effects

    def of(self, nodes):
        origins = set()
        for node in nodes:
            used, effects = self._scan(node)
            origins |= effects | {e for e, tainted in self._tainted.items() if used & tainted}
        return origins


def _is_main_guard(node):
    return (isinstance(node, ast.If) and isinstance(node.test, ast.Compare)
            and isinstance(node.test.left, ast.Name) and node.test.left.id == "__name__"
            and isinstance(node.test.ops[0], ast.Eq))


def _run_on_import(tree):
    """Return the nodes that run as soon as the module is imported."""
    found, pending = set(), [tree]
    while pending:
        node = pending.pop()
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
            pending.extend([*node.decorator_list, node.args])
        elif _is_main_guard(node):
            pending.extend(node.orelse)
        elif not isinstance(node, ast.Lambda):
            found.add(node)
            pending.extend(ast.iter_child_nodes(node))
    return found


def _check_call(call, names, origins, runs_on_import, is_install_script):
    """Yield (severity, rule, message) for a call.

    A function passed as an argument counts as called: Thread(target=os.system).
    """
    arguments = [*call.args, *(keyword.value for keyword in call.keywords)]
    function = names.resolve(call.func)
    effects = names.effects(call.func)
    if "isinstance" not in function:
        effects = effects.union(*map(names.effects, arguments))

    found = origins.of(arguments) if effects & {EXECUTE, IMPORT, PROCESS} else set()
    if DECODE in found:
        yield Severity.HIGH, "hidden-code", "runs decoded data"
    if NETWORK in found:
        yield Severity.HIGH, "hidden-code", "runs downloaded data"
    if EXECUTE in effects and not found:
        yield Severity.MEDIUM, "dynamic-code", "runs code built at run time"
    if is_install_script and NETWORK in effects:
        yield Severity.HIGH, "install-script", "uses the network during installation"
    elif is_install_script and PROCESS in effects:
        yield Severity.MEDIUM, "install-script", "starts other programs during installation"
    elif runs_on_import and effects & {PROCESS, NETWORK}:
        yield Severity.MEDIUM, "import-time", "starts programs or uses the network on mere import"
    for effect in effects & LOW_EFFECTS.keys():
        yield Severity.LOW, effect, LOW_EFFECTS[effect]

    if ("getattr" in function and len(call.args) > 1 and not _string(call.args[1])
            and names.resolve(call.args[0]) & OBFUSCATION_TARGETS):
        yield OBFUSCATION


def _is_encoded(value):
    if isinstance(value, bytes):
        value = value.decode("latin-1")
        if len(value) >= 1000 and not value.isprintable() and not value.isascii():
            return True
    lines = value.split()
    if all(len(line) >= MIN_WRAPPED_LINE for line in lines[:-1]):
        value = "".join(lines)
    return bool(ENCODED.search(value))


def _check_constant(path, node):
    value = node.value
    text = value.decode("latin-1") if isinstance(value, bytes) else value
    for finding in check_text(path, text, CONTENT_RULES):
        yield Finding(finding.severity, finding.rule, path, finding.message, node.lineno,
                      finding.excerpt)
    if _is_encoded(value):
        yield Finding(Severity.MEDIUM, "encoded-data", path, "long encoded data", node.lineno,
                      text[:200])


def _check_tree(path, tree, lines):
    nodes = list(ast.walk(tree))
    run_on_import = _run_on_import(tree)
    names = Names(nodes)
    origins = Origins(nodes, names)
    is_install_script = bool(INSTALL_SCRIPT.search(path))

    for node in nodes:
        found = ()
        if isinstance(node, ast.Call):
            found = _check_call(node, names, origins, node in run_on_import,
                                is_install_script)
        elif isinstance(node, ast.Constant) and isinstance(node.value, (str, bytes)):
            yield from _check_constant(path, node)
        elif (isinstance(node, ast.Attribute) and node.attr == "__dict__"
              and names.resolve(node.value) & OBFUSCATION_TARGETS):
            found = [OBFUSCATION]
        for severity, rule, message in found:
            excerpt = "".join(lines[node.lineno - 1:node.lineno])
            yield Finding(severity, rule, path, message, node.lineno, excerpt)


def _check_source(path, source, text):
    """Check Python source, as str or bytes. text: what to quote from."""
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")     # they would print untrusted text
            tree = ast.parse(source)
        return list(_check_tree(path, tree, normalize_newlines(text).split("\n")))
    except (SyntaxError, ValueError, RecursionError, MemoryError) as error:
        return [Finding(Severity.MEDIUM, "not-scanned", path,
                        f"cannot be parsed as Python: {type(error).__name__}")]


def _check_encoding(file):
    try:
        encoding, _ = tokenize.detect_encoding(io.BytesIO(file.data).readline)
    except SyntaxError:
        return      # reported by _check_source
    if not USUAL_ENCODING.search(encoding.lower()):
        yield Finding(Severity.MEDIUM, "hidden-text", file.path,
                      "unusual encoding: Python may read other code than you see",
                      excerpt=encoding)


def _check_notebook(file):
    try:
        cells = [(number, "".join(cell["source"]))
                 for number, cell in enumerate(json.loads(file.data)["cells"], 1)
                 if cell["cell_type"] == "code"]
    except (ValueError, KeyError, TypeError, RecursionError) as error:
        yield Finding(Severity.MEDIUM, "not-scanned", file.path,
                      f"invalid notebook: {type(error).__name__}")
        return
    for number, source in cells:
        if source.startswith("%%"):
            continue    # another language: the text rules cover it
        source = NOTEBOOK_COMMAND.sub(r"\1pass #", source)
        yield from _check_source(f"{file.path}[{number}]", source, source)


def check(file):
    if file.suffix == ".ipynb":
        yield from _check_notebook(file)
    elif file.is_text and (file.suffix in {".py", ".pyw"} or PYTHON_SHEBANG.search(file.data)):
        yield from _check_encoding(file)
        yield from _check_source(file.path, file.data, file.text)
