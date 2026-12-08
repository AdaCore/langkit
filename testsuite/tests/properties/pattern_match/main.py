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

def_a_node = u.root[0]
def_b_node = u.root[1]
def_c_node = u.root[2]
expr_node = def_a_node.f_expr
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
    ("p_match_type_node", def_a_node),
    ("p_match_type_node", expr_node),
    ("p_match_type_node", other_node),
    ("p_match_type_entity", None),
    ("p_match_type_entity", def_a_node),
    ("p_match_type_entity", expr_node),
    ("p_match_type_entity", other_node),
    ("p_match_type_refined_node", def_a_node),
    ("p_match_type_refined_node", other_node),
    ("p_match_type_refined_entity", def_a_node),
    ("p_match_type_refined_entity", other_node),
    ("p_match_details_node", def_a_node),
    ("p_match_details_node", def_b_node),
    ("p_match_details_node", def_c_node),
    ("p_match_details_entity", def_a_node),
    ("p_match_details_entity", other_node),
    ("p_match_details_call", def_a_node, 1, 0),
    ("p_match_details_call", def_a_node, 1, 2),
    ("p_match_details_call", other_node, 1, 2),
    ("p_match_details_multi", def_a_node, 1, 0),
    ("p_match_details_multi", def_a_node, 0, 2),
    ("p_match_details_multi", def_a_node, 1, 2),
    ("p_match_details_destruct", libfoolang.MyStruct(1, 2)),
    ("p_match_details_destruct", libfoolang.MyStruct(3, 100)),
    ("p_match_details_destruct", libfoolang.MyStruct(200, 4)),
    ("p_match_details_destruct", libfoolang.MyStruct(200, 100)),
    ("p_match_details_destruct", libfoolang.MyStruct(5, 60)),
    ("p_match_any_type", def_a_node, 1),
    ("p_match_any_type", def_a_node, 0),
    ("p_match_any_type", other_node, 0),
    ("p_match_list_empty", []),
    ("p_match_list_empty", [0]),
    ("p_match_list_empty_ellipsis", []),
    ("p_match_list_empty_ellipsis", [0]),
    ("p_match_list_one", []),
    ("p_match_list_one", [1]),
    ("p_match_list_one", [2]),
    ("p_match_list_one", [1, 2]),
    ("p_match_list_one_ellipsis", []),
    ("p_match_list_one_ellipsis", [1]),
    ("p_match_list_one_ellipsis", [2]),
    ("p_match_list_one_ellipsis", [1, 2]),
    ("p_match_list_many", []),
    ("p_match_list_many", [0]),
    ("p_match_list_many", [0, 1]),
    ("p_match_list_many", [0, 1, 2]),
    ("p_match_list_many", [1, 2, 3]),
    ("p_match_list_many", [0, 1, 2, 3]),
    ("p_match_list_many_ellipsis", []),
    ("p_match_list_many_ellipsis", [0]),
    ("p_match_list_many_ellipsis", [0, 1]),
    ("p_match_list_many_ellipsis", [0, 1, 2]),
    ("p_match_list_many_ellipsis", [1, 2, 3]),
    ("p_match_list_many_ellipsis", [0, 1, 2, 3]),
]:
    print(f"{prop}({', '.join(repr(a) for a in args)}) =")
    print("  ", getattr(u.root, prop)(*args))

print("main.py: Done.")
