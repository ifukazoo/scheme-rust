
import sp.lexer as le
import sp.token as tk
import sp.parser as ps
import sp.atom as at


def test_parse():
    input = "1"
    toks = le.lex(input)
    elem = ps.parse(toks)
    assert at.Atom == type(elem)
    assert "number" == elem.kind
    assert 1 == elem.value

    input = "(+ 1 2)"
    toks = le.lex(input)
    elem = ps.parse(toks)
    assert list == type(elem)

    elem = elem[0]
    assert at.Atom == type(elem)
    assert "app" == elem.kind
    assert "+" == elem.value
