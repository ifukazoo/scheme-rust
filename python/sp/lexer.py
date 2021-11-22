import sp.token as tk


def lex(input):
    toks = []
    s = input
    while len(s) > 0:
        if s[0].isspace():
            s = s[1:]
        elif s[0].isdigit():
            s, tok = lex_number(s)
            toks.append(tok)
        else:
            pass

    return toks


def lex_number(s):
    n = 0
    while(len(s) > 0 and s[0].isdigit()):
        n = n * 10 + int(s[0])
        s = s[1:]

    return s, (tk.NUMBER, n)
