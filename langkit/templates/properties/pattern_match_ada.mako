## vim: filetype=makoada

<%namespace name="scopes" file="scopes_ada.mako" />

% for m in expr.matchers:
   ${scopes.start_scope(m.scope)}

   ## Evaluate the guard, and keep track of whether it matched
   ${m.guard.render_pre()}
   ${assign_var(expr.done_var, m.guard.render_expr())}

   ## If it matched, we can evaluate the corresponding sub-expression and be
   ## done with the pattern match expression as a whole.
   if ${expr.done_var.codegen_name} then
      ${m.expr.render_pre()}
      ${assign_var(expr.result_var, m.expr.render_expr())}
   end if;

   ## Regardless of whether we matched, the scope dedicated to the guard and
   ## the sub-expression must be finalized.
   ${scopes.finalize_scope(m.scope)}
   if ${expr.done_var.codegen_name} then
      goto ${expr.end_label};
   end if;
% endfor

<<${expr.end_label}>>
null;
