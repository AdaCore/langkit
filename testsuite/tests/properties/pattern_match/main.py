import sys

import libfoolang


print("main.py: Running...")

ctx = libfoolang.AnalysisContext()
u = ctx.get_from_buffer(
    "main.txt",
    b"""
def a
    (1 + (2 + c))
def b
    ((10 + (20 + a)) + 30)
def c
    100
""",
)
if u.diagnostics:
    for d in u.diagnostics:
        print(d)
    sys.exit(1)

def_node = u.root[0]
expr_node = def_node.f_expr
other_node = u.root

for prop, *args in [
    ("p_match_binding_1", False),
    ("p_match_binding_1", True),
    ("p_match_binding_2", False),
    ("p_match_binding_2", True),
    ("p_match_bool", False),
    ("p_match_bool", True),
    ("p_match_int", 5),
    ("p_match_int", 10),
    ("p_match_int", 20),
    ("p_match_enum", libfoolang.MyEnum.a),
    ("p_match_enum", libfoolang.MyEnum.b),
    ("p_match_enum", libfoolang.MyEnum.c),
    ("p_match_string", "foo"),
    ("p_match_string", "bar"),
    ("p_match_string", ""),
    ("p_match_string", "unknown"),
    ("p_match_null", None),
    ("p_match_null", u.root),
    ("p_match_not", 0),
    ("p_match_not", 1),
    ("p_match_or", 0),
    ("p_match_or", 1),
    ("p_match_or", 20),
    ("p_match_or", 5),
    ("p_match_type_node", None),
    ("p_match_type_node", def_node),
    ("p_match_type_node", expr_node),
    ("p_match_type_node", other_node),
    ("p_match_type_entity", None),
    ("p_match_type_entity", def_node),
    ("p_match_type_entity", expr_node),
    ("p_match_type_entity", other_node),
    ("p_match_type_refined_node", def_node),
    ("p_match_type_refined_node", other_node),
    ("p_match_type_refined_entity", def_node),
    ("p_match_type_refined_entity", other_node),
]:
    print(f"{prop}({', '.join(repr(a) for a in args)}) =")
    print("  ", getattr(u.root, prop)(*args))

print("main.py: Done.")
