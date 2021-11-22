#!/usr/bin/env python
# coding: -utf8

import sp.lexer as le
import sp.token as tk


def test_lex():
    input = "1"
    toks = le.lex(input)
    assert [(tk.NUMBER, 1)] == toks

    input = "1 12"
    toks = le.lex(input)
    assert [(tk.NUMBER, 1), (tk.NUMBER, 12)] == toks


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

# def test_lex():
#     input= "1"
#     t= le.lex(input)
#     assert to.NUMBER == t
