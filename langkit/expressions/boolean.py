from __future__ import annotations

import dataclasses
import enum

from langkit.compiled_types import T
from langkit.diagnostics import Location
from langkit.expressions.base import (
    BasicExpr,
    CallExpr,
    ComputingExpr,
    Expr,
    ExprDebugInfo,
    LocalVars,
    PropertyDef,
    VariableExpr,
    render,
)
import langkit.names as names


def make_eq_expr(
    debug_info: ExprDebugInfo | None,
    lhs: Expr,
    rhs: Expr,
) -> Expr:
    """
    Return an expression to check the equality between ``lhs`` and ``rhs``.
    """
    from langkit.expressions.structs import CastExpr

    if lhs.type.is_entity_type:
        if lhs.type != T.entity:
            lhs = CastExpr(None, lhs, T.entity)
        if rhs.type != T.entity:
            rhs = CastExpr(None, rhs, T.entity)
        return CallExpr(
            debug_info, "Is_Equiv", "Equivalent", T.Bool, [lhs, rhs]
        )
    elif lhs.type.has_equivalent_function:
        return CallExpr(
            debug_info,
            "Is_Equal",
            "Equivalent",
            T.Bool,
            [lhs, rhs],
        )
    else:
        return BasicExpr(debug_info, "Is_Equal", "{} = {}", T.Bool, [lhs, rhs])


class OrderingTestKind(enum.Enum):
    less_than = enum.auto()
    less_or_equal = enum.auto()
    greater_than = enum.auto()
    greater_or_equal = enum.auto()


ordering_test_ada_operator = {
    OrderingTestKind.less_than: "<",
    OrderingTestKind.less_or_equal: "<=",
    OrderingTestKind.greater_than: ">",
    OrderingTestKind.greater_or_equal: ">=",
}


class OrderingTestExpr(BasicExpr):
    """
    Expression for ordering test expression (less than, greater than).
    """

    pretty_class_name = "OrdTest"

    def __init__(
        self,
        debug_info: ExprDebugInfo | None,
        operator: OrderingTestKind,
        lhs: Expr,
        rhs: Expr,
    ):
        self.operator = operator
        self.lhs = lhs
        self.rhs = rhs

        template = "{{}} {} {{}}".format(
            ordering_test_ada_operator[self.operator]
        )

        super().__init__(
            debug_info, "Comp_Result", template, T.Bool, [lhs, rhs]
        )

    @property
    def subexprs(self) -> dict:
        return {"op": self.operator, "lhs": self.lhs, "rhs": self.rhs}

    def __repr__(self) -> str:
        return "<OrderingTestExpr {}>".format(self.operator)

    @staticmethod
    def make_compare_nodes(
        debug_info: ExprDebugInfo | None,
        current_property: PropertyDef,
        operator: OrderingTestKind,
        left: Expr,
        right: Expr,
    ) -> Expr:
        """
        Return an expression that performs an ordering test on two nodes.

        :param debug_info: Debug information for the expression to return.
        :param current_property: Property that owns this expression.
        :param operator: Comparison operator.
        :param left: Comparison left operand.
        :param right: Comparison right operand.
        """
        relation = names.Name.from_lower(operator.name).camel_with_underscores
        return CallExpr(
            debug_info,
            "Node_Comp",
            "Compare",
            T.Bool,
            [current_property.node_var.ref_expr, left, right, relation],
        )


class IfExpr(ComputingExpr):
    """
    Return `then` if `cond` is true, return `else_then` otherwise.
    """

    pretty_class_name = "If"

    def __init__(
        self,
        debug_info: ExprDebugInfo | None,
        cond: Expr,
        then: Expr,
        else_then: Expr,
    ):
        """
        :param cond: A boolean expression.
        :param then: If "cond" is evaluated to true, this part is returned.
        :param else_then: If "cond" is evaluated to false, this part is
            returned.
        """
        self.cond = cond
        self.then = then
        self.else_then = else_then
        self.static_type = then.type

        super().__init__(debug_info, "If_Result")

    def _render_pre(self) -> str:
        return render("properties/if_ada", expr=self)

    @property
    def subexprs(self) -> dict:
        return {
            "0-cond": self.cond,
            "1-then": self.then,
            "2-else": self.else_then,
        }

    def __repr__(self) -> str:
        return "<IfExpr>"


class PatternMatchExpr(ComputingExpr):
    """
    Specialized if/elsif/.../else expression for pattern matching branches.

    This expression allows representing control flow equivalent to::

       if guard_1
       then sub_expr_1

       elif guard_2
       then sub_expr_2

       ...

       else (last_guard; last_sub_expr)

    Note that scope for matcher 1 (to cover the evaluation of ``guard_1`` and
    ``$sub_expr_1``) must be finalized either when done evaluating
    ``sub_expr_1`` or just before falling back to ``guard_2``: this cannot be
    done with trees of ``IfExpr`` nodes, hence the need for this dedicated
    node.

    Also note that the last guard is evaluated even though we know it is going
    to be true so that necessary side effects (bindings) happen before the
    sub-expression evaluation starts.
    """

    @dataclasses.dataclass(frozen=True)
    class Matcher:
        guard: Expr
        """
        Boolean expression that initializes bindings for the matcher and
        evaluates to whether the matcher accepts the input value.
        """

        expr: Expr
        """
        Sub-expression that evaluates the result of the pattern match
        expression as a whole when the guard accepted the input value.
        """

        scope: LocalVars.Scope
        """
        Scope of local variables for the guard and the sub-expression. Must be
        finalized when the guard failed or when the sub-expression evaluation
        has completed.
        """

    def __init__(
        self,
        debug_info: ExprDebugInfo | None,
        matchers: list[PatternMatchExpr.Matcher],
    ):
        vars = PropertyDef.get().vars
        self.static_type = matchers[0].expr.type
        self.matchers = matchers

        self.done_var = vars.create(
            location=Location.builtin,
            codegen_name="Pattern_Match_Done",
            type=T.Bool,
        )
        """
        Local boolean variable used to track when one matcher accepted the
        input value.
        """

        self.end_label = vars.create_unique_id("Pattern_Match_End")
        """
        Label in the Ada code so that matcher code can jump to it after one
        matcher has accepted the input, in order to skip the evaluation of the
        remaining matchers.
        """

        super().__init__(debug_info, "Pattern_Match_Result")

    def _render_pre(self) -> str:
        return render("properties/pattern_match_ada", expr=self)

    @property
    def subexprs(self) -> dict:
        result = {}
        for i, m in enumerate(self.matchers):
            result[f"{i}-guard"] = m.guard
            result[f"{i}-expr"] = m.expr
        return result

    def __repr__(self) -> str:
        return "<PatternMatchExpr>"


def make_not_expr(debug_info: ExprDebugInfo | None, expr: Expr) -> Expr:
    """
    Return an expression that evaluates to true if its sub-expression
    evaluates to false and conversely.
    """
    return BasicExpr(debug_info, "Not_Val", "not ({})", T.Bool, [expr])


class ThenExpr(ComputingExpr):
    """
    Evaluate and return the result of `then_fn` if `expr` is not null.
    Otherwise, evaluate and return the result of `default_val`.

    For instance, to evaluate the property of a node or return false when this
    node is null::

        node.then(lambda n: n.my_property,
                  False)
    """

    pretty_name = "Then"

    def __init__(
        self,
        debug_info: ExprDebugInfo | None,
        expr: Expr,
        var_expr: VariableExpr,
        then_expr: Expr,
        default_expr: Expr,
    ):
        self.expr = expr
        self.var_expr = var_expr
        self.then_expr = then_expr
        self.default_expr = default_expr
        self.static_type = self.then_expr.type

        super().__init__(debug_info, "Result_Var")

    def _render_pre(self) -> str:
        return render("properties/then_ada", then=self)

    @property
    def subexprs(self) -> dict:
        return {
            "0-prefix": self.expr,
            "1-then": self.then_expr,
            "2-default": self.default_expr,
        }

    def _bindings(self) -> list[VariableExpr]:
        return [self.var_expr]

    def __repr__(self) -> str:
        return "<ThenExpr>"
