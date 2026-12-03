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
]:
    print(f"{prop}({', '.join(repr(a) for a in args)}) =")
    print("  ", getattr(u.root, prop)(*args))

print("main.py: Done.")
