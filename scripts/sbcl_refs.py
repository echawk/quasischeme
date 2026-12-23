"""Count SBCL package references readable on a host without :SBCL."""

from pathlib import Path
import re


# Read boundaries matter: the token after a commented or quoted form
# is outside its guard. Keep strings, character literals and escaped
# symbols whole, even when they contain parentheses or reader prefixes.
TOKEN = re.compile(
    r"""(?P<space>\s+)|(?P<line>;[^\n]*)|(?P<block>\#\|)"""
    r"""|"(?:\\[\s\S]|[^"\\])*" """
    r"""|\#\\(?:[^\s()";'\x60,|\\]+|[\s\S])"""
    r"""|\#[+-]|\#\d*(?:[aAcCpPsS]?(?=\()|=)|\#[.']|,@|[()'\x60,]"""
    r"""|(?:\\[\s\S]|\|(?:\\[\s\S]|[^|\\])*\||[^\s()";'\x60,|\\])+""",
    re.VERBOSE,
)
BLOCK = re.compile(r"#\||\|#")
PACKAGE = re.compile(r"(?:sb-[\w-]+|\|sb-[\w-]+\|):", re.IGNORECASE)
HOST_FILES = {"sbcl-compiler.lisp", "sbcl-vops.lisp", "sbcl-vops-x86-64.lisp"}


def tokens(source):
    offset = 0
    line = 1
    while offset < len(source):
        token = TOKEN.match(source, offset)
        if token is None:
            raise ValueError(f"unrecognized reader syntax on line {line}")
        end = token.end()
        if token.lastgroup == "block":
            depth = 1
            for marker in BLOCK.finditer(source, end):
                depth += 1 if marker[0] == "#|" else -1
                if depth == 0:
                    end = marker.end()
                    break
            else:
                raise ValueError(f"unterminated block comment on line {line}")
        if token.lastgroup is None:
            yield token[0], line
        line += source.count("\n", offset, end)
        offset = end


def feature(token, rest):
    """True, false, or unknown when :SBCL is absent."""
    if token != "(":
        name = token.lstrip(":")
        return False if name.lower() == "sbcl" or name == "|SBCL|" else None
    operator = next(rest)[0].lower().lstrip(":")
    values = []
    for item, _ in rest:
        if item == ")":
            break
        values.append(feature(item, rest))
    if operator == "and":
        return False if False in values else None if None in values else True
    if operator == "or":
        return True if True in values else None if None in values else False
    if operator == "not" and len(values) == 1:
        return None if values[0] is None else not values[0]
    raise ValueError(f"invalid feature expression {operator!r}")


def scan_form(token, line, rest, active, references):
    if token in ("#+", "#-"):
        value = feature(next(rest)[0], rest)
        body, body_line = next(rest)
        suppressed = value is False if token == "#+" else value is True
        scan_form(body, body_line, rest, active and not suppressed, references)
    elif token == "(":
        for item, item_line in rest:
            if item == ")":
                return
            scan_form(item, item_line, rest, active, references)
        raise ValueError(f"unterminated list on line {line}")
    elif token in ("'", "`", ",", ",@", "#'", "#.") or re.fullmatch(r"#\d*(?:[aAcCpPsS]?|=)", token):
        item, item_line = next(rest)
        scan_form(item, item_line, rest, active, references)
    elif active and PACKAGE.match(token):
        references.append((line, token))


def references_in(source):
    rest = tokens(source)
    references = []
    try:
        for token, line in rest:
            scan_form(token, line, rest, True, references)
    except StopIteration as error:
        raise ValueError("unexpected end of Lisp source") from error
    return references


def unguarded_references(root):
    paths = sorted((root / "src").rglob("*.lisp"))
    for path in paths:
        if path.parent == root / "src" and path.name in HOST_FILES:
            continue
        try:
            references = references_in(path.read_text(encoding="utf-8"))
        except ValueError as error:
            raise ValueError(f"{path.relative_to(root)}: {error}") from error
        yield from ((path.relative_to(root), line, ref) for line, ref in references)


if __name__ == "__main__":
    matches = list(unguarded_references(Path(__file__).resolve().parent.parent))
    for path, line, ref in matches:
        print(f"{path}:{line}: {ref}")
    print(f"Unguarded SBCL references: {len(matches)}")
