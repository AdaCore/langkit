import sys

import libfoolang


print("main.py: Running...")

ctx = libfoolang.AnalysisContext()
u = ctx.get_from_buffer("main.txt", b"def example")
if u.diagnostics:
    for d in u.diagnostics:
        print(d)
    sys.exit(1)

n = u.root[0]

for name, *args in [
    ("p_is_null_a_def", n),
    ("p_is_null_a_def_or_example", n),
    ("p_is_a_pattern", libfoolang.MyStruct(None, 1)),
    ("p_is_a_pattern", libfoolang.MyStruct(n.f_example, 1)),
    ("p_is_a_pattern", libfoolang.MyStruct(n, 1)),
    ("p_is_a_pattern", libfoolang.MyStruct(n, 2)),
]:
    print(
        f"{name}({', '.join(str(a) for a in args)})"
        f" = {getattr(n, name)(*args)}"
    )

print("main.py: Done.")
