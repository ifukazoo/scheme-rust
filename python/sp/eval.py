
def eval(ast):
    if type(ast) != list:
        if ast.kind == "number":
            return ast.value
        else:
            raise
    else:
        raise
