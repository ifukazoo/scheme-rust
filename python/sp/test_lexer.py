#!/usr/bin/env python
# coding: -utf8

import sp.lexer as le
import sp.token as to


def test_lex():
    input = "1"
    t = le.lex(input)
    assert to.NUMBER == t
