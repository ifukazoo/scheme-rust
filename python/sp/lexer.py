from token import LPAR
from sp.token import Token as tk


def lex(input):
    """
    字句解析

    Returns:
        list: [token, (token,value)]
    """
    toks = []
    s = input
    while len(s) > 0:
        if s[0].isspace():
            s = s[1:]
        elif s[0].isdigit():
            s, tok = lex_number(s)
            toks.append(tok)
        elif s[0] == "(":
            toks.append((tk.LPAREN, None))
            s = s[1:]
        elif s[0] == "+":
            toks.append((tk.PLUS, None))
            s = s[1:]
        elif s[0] == ")":
            toks.append((tk.RPAREN, None))
            s = s[1:]
        else:
            break

    return toks


def lex_number(s):
    n = 0
    while(len(s) > 0 and s[0].isdigit()):
        n = n * 10 + int(s[0])
        s = s[1:]

    return s, (tk.NUMBER, n)
