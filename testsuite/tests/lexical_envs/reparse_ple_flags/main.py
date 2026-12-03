import libfoolang


def check(node, name=None):
    for diagnostic in node.unit.diagnostics:
        print(diagnostic)
    if name is None:
        print(f"{node} resolves to {node.p_resolve}")
    else:
        print(f"Lookup {name!r} from {node} resolves to {node.p_lookup(name)}")
    print()


ctx = libfoolang.AnalysisContext()
ctx.discard_errors_in_populate_lexical_env(False)
unit = ctx.get_from_buffer("test.txt", "a {} b {}")

# Request population of root 1 only
print("Initial parsing:")
check(unit.root[0].f_name)

# The "+ b" clause makes population of root 1 also populate root 2 during
# reparse. Resolving b afterward must not populate root 2 a second time.
unit.reparse("a + b {} b {}")
print("After adding the dependency:")
check(unit.root[1].f_name)

# Remove "+ b". Root 2 now relies on the explicit request above for
# automatic population. Look up b from root 1 without triggering PLE
# on root 2.
unit.reparse("a {} b {}")
print("After removing the dependency:")
check(unit.root[0].f_name, "b")
