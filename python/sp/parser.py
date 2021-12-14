import sp.atom as at
from sp.token import Token as tk


def parse(tokens):
    """
    構文解析

    Args:
        list: [(token, value), (token, value), ...]
    Returns:
        Atom, [Atom]
    """

    if len(tokens) == 1:
        return parse_atom(tokens[0])
    else:
        return parse_paren(tokens)


def parse_atom(elem):
    kind, val = elem
    if kind == tk.NUMBER:
        return at.Atom("number", val)
    elif kind == tk.PLUS:
        return at.Atom("app", "+")
    else:
        raise


def parse_paren(elem):
    head,  tail = elem[0], elem[1:]
    kind, val = head
    if kind != tk.LPAREN:
        raise
    else:
        lst = []
        while True:
            head,  tail = tail[0], tail[1:]
            kind, val = head
            if kind == tk.RPAREN:
                break
            else:
                lst.append(parse_atom(head))
        return lst
