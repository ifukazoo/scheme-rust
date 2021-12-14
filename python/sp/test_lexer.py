import sp.lexer as le
from sp.token import Token as tk


def test_lex():
    input = "1"
    toks = le.lex(input)
    assert [(tk.NUMBER, 1)] == toks

    input = "1 12"
    toks = le.lex(input)
    assert [(tk.NUMBER, 1), (tk.NUMBER, 12)] == toks

    input = "(+ 1 2 )"
    toks = le.lex(input)
    assert [(tk.LPAREN, None), (tk.PLUS, None), (tk.NUMBER, 1),
            (tk.NUMBER, 2), (tk.RPAREN, None)] == toks


def test_lex_int():
    input = "1"
    tok = le.lex_number(input)
    assert ("", (tk.NUMBER, 1)) == tok

    input = "123"
    tok = le.lex_number(input)
    assert ("", (tk.NUMBER, 123)) == tok

    input = "123a"
    tok = le.lex_number(input)
    assert ("a", (tk.NUMBER, 123)) == tok

    input = "123a123"
    tok = le.lex_number(input)
    assert ("a123", (tk.NUMBER, 123)) == tok
