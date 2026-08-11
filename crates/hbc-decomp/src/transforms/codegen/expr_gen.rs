use super::{indent_multiline, Codegen};

impl Codegen {
    // Generate code for an expression. Handles all types recursively so that
    // inline function bodies and import comments are applied at any nesting depth.
    pub(super) fn generate_expr(&self, expr: &crate::ir::Expression) -> String {
        use crate::ir::{Constant, Expression, Value};

        match expr {
            Expression::Value(v) => format!("{v}"),
            Expression::Binary { op, left, right } => {
                let prec = op.precedence();
                // Exponentiation (**) is right-associative: left needs higher threshold
                // All other operators are left-associative: right needs higher threshold
                let (l_prec, r_prec) = if matches!(op, crate::ir::BinaryOp::Exp) {
                    (prec + 1, prec) // right-assoc: parens on left if same prec
                } else {
                    (prec, prec + 1) // left-assoc: parens on right if same prec
                };
                let l = self.generate_expr_with_parens(left, l_prec);
                let r = self.generate_expr_with_parens(right, r_prec);
                format!("{l} {op} {r}")
            }
            Expression::Unary { op, operand } => {
                // Optimize !comparison → negated comparison (e.g., !(x < y) → x >= y)
                if matches!(op, crate::ir::UnaryOp::Not) {
                    if let Expression::Binary {
                        op: bin_op,
                        left,
                        right,
                    } = operand.as_ref()
                    {
                        let negated = match bin_op {
                            crate::ir::BinaryOp::Eq => Some(crate::ir::BinaryOp::Neq),
                            crate::ir::BinaryOp::Neq => Some(crate::ir::BinaryOp::Eq),
                            crate::ir::BinaryOp::StrictEq => Some(crate::ir::BinaryOp::StrictNeq),
                            crate::ir::BinaryOp::StrictNeq => Some(crate::ir::BinaryOp::StrictEq),
                            crate::ir::BinaryOp::Lt => Some(crate::ir::BinaryOp::Ge),
                            crate::ir::BinaryOp::Le => Some(crate::ir::BinaryOp::Gt),
                            crate::ir::BinaryOp::Gt => Some(crate::ir::BinaryOp::Le),
                            crate::ir::BinaryOp::Ge => Some(crate::ir::BinaryOp::Lt),
                            _ => None,
                        };
                        if let Some(neg_op) = negated {
                            let prec = neg_op.precedence();
                            let l = self.generate_expr_with_parens(left, prec);
                            let r = self.generate_expr_with_parens(right, prec);
                            return format!("{l} {neg_op} {r}");
                        }
                        // Non-comparison binary: add parens to avoid precedence issues
                        return format!("{op}({})", self.generate_expr(operand));
                    }
                }
                // For unary applied to non-binary expressions, check if parens needed
                match operand.as_ref() {
                    Expression::Conditional { .. } | Expression::Assignment { .. } => {
                        format!("{op}({})", self.generate_expr(operand))
                    }
                    _ => format!("{op}{}", self.generate_expr(operand)),
                }
            }
            Expression::Conditional {
                condition,
                then_expr,
                else_expr,
            } => {
                // Ternary precedence is low; parenthesize nested ternaries on the
                // consequent, and arrows/functions/assignments in either branch
                // (`a ? (x) => x : y` is a SyntaxError without parens).
                const TERNARY_PREC: u8 = 2;
                format!(
                    "{} ? {} : {}",
                    self.generate_expr_with_parens(condition, TERNARY_PREC + 1),
                    self.generate_expr_with_parens(then_expr, TERNARY_PREC + 1),
                    self.generate_expr_with_parens(else_expr, TERNARY_PREC)
                )
            }
            Expression::Member {
                object,
                property,
                optional,
            } => {
                let obj = self.generate_expr(object);
                let opt = if *optional { "?" } else { "" };
                self.format_member_access(&obj, opt, property)
            }
            Expression::Call { callee, arguments } => {
                // In ESM mode, try to resolve require calls to readable require("moduleName")
                if self.esm_mode {
                    if let Some(mod_name) = self.resolve_require_module(expr) {
                        return format!("require(\"{mod_name}\")");
                    }
                }

                let mut comment = String::new();
                // function F(){}(args) is a SyntaxError; must be (function F(){})(args)
                let callee_str = match callee.as_ref() {
                    Expression::Function { .. } => {
                        format!("({})", self.generate_expr(callee))
                    }
                    _ => self.generate_expr(callee),
                };

                if self.is_require_expr(callee) {
                    if let Some(map) = &self.import_map {
                        let id_arg = Self::effective_args(arguments).first();
                        if let Some(Expression::Value(Value::Constant(Constant::Integer(id)))) =
                            id_arg
                        {
                            if let Ok(id) = u32::try_from(*id) {
                                if let Some(name) = map.get(&id) {
                                    comment = format!(" /* {name} */");
                                }
                            }
                        }
                    }
                }

                self.format_call(&callee_str, Some(callee.as_ref()), arguments, &comment)
            }
            Expression::New { callee, arguments } => {
                format!(
                    "new {}({})",
                    self.generate_expr(callee),
                    self.join_exprs(arguments)
                )
            }
            Expression::Array { elements } => {
                let elems: Vec<String> = elements
                    .iter()
                    .map(|e| {
                        e.as_ref()
                            .map(|x| self.generate_expr(x))
                            .unwrap_or_default()
                    })
                    .collect();
                let has_multiline = elems.iter().any(|e| e.contains('\n'));
                if has_multiline {
                    let indent = self.current_indent();
                    let inner_indent = format!("{indent}  ");
                    let items = elems
                        .iter()
                        .map(|e| indent_multiline(e, &inner_indent))
                        .collect::<Vec<_>>()
                        .join(",\n");
                    format!("[\n{items}\n{indent}]")
                } else {
                    format!("[{}]", elems.join(", "))
                }
            }
            Expression::Object { properties } => {
                if properties.is_empty() {
                    "{}".to_string()
                } else {
                    let props: Vec<String> =
                        properties.iter().map(|p| self.format_property(p)).collect();
                    let has_multiline = props.iter().any(|p| p.contains('\n'));
                    if has_multiline {
                        let indent = self.current_indent();
                        let inner_indent = format!("{indent}  ");
                        let items = props
                            .iter()
                            .map(|p| indent_multiline(p, &inner_indent))
                            .collect::<Vec<_>>()
                            .join(",\n");
                        format!("{{\n{items}\n{indent}}}")
                    } else {
                        format!("{{ {} }}", props.join(", "))
                    }
                }
            }
            Expression::Function {
                id,
                name,
                is_arrow,
                is_async,
                is_generator,
            } => {
                if let Some(rendered) = self.inline_bodies.get(&id.0) {
                    // Re-indent based on current context: first line stays, rest get current indent
                    if self.indent_level > 0 {
                        let indent = self.current_indent();
                        let mut lines = rendered.lines();
                        let mut result = String::new();
                        if let Some(first) = lines.next() {
                            result.push_str(first);
                        }
                        for line in lines {
                            result.push('\n');
                            if !line.is_empty() {
                                result.push_str(&indent);
                            }
                            result.push_str(line);
                        }
                        result
                    } else {
                        rendered.clone()
                    }
                } else {
                    let async_prefix = if *is_async { "async " } else { "" };
                    // Async generators (Babel pattern) render as async, not function*
                    let gen_star = if *is_generator && !*is_async { "*" } else { "" };
                    match (is_arrow, name) {
                        (true, Some(n)) => {
                            let n = crate::util::sanitize_identifier(n);
                            format!("{async_prefix}function {n}() {{ /* compiled code */ }}")
                        }
                        (true, None) => {
                            format!("{async_prefix}() => {{ /* compiled code */ }}")
                        }
                        (false, Some(n)) => {
                            let n = crate::util::sanitize_identifier(n);
                            format!(
                                "{async_prefix}function{gen_star} {n}() {{ /* compiled code */ }}"
                            )
                        }
                        (false, None) => format!(
                            "/* F{} */ {}function{}() {{ /* compiled code */ }}",
                            id.0, async_prefix, gen_star
                        ),
                    }
                }
            }
            Expression::Assignment { target, value } => {
                // RHS may be an arrow/function that needs parens under assignment
                // only when nested further; bare `x = (a) => a` is fine unparenthesized
                // in JS, but we still parenthesize lower-precedence forms for safety.
                format!(
                    "{} = {}",
                    self.generate_expr(target),
                    self.generate_expr(value)
                )
            }
            Expression::Spread(inner) => format!("...{}", self.generate_expr(inner)),
            Expression::TemplateLiteral {
                quasis,
                expressions,
            } => {
                let mut out = String::from("`");
                for (i, quasi) in quasis.iter().enumerate() {
                    // Escape raw backticks / ${ / backslashes so nested template
                    // text doesn't terminate the outer literal early.
                    out.push_str(&escape_template_quasi(quasi));
                    if let Some(e) = expressions.get(i) {
                        out.push_str(&format!("${{{}}}", self.generate_expr(e)));
                    }
                }
                out.push('`');
                out
            }
            Expression::RegExp { pattern, flags } => format!("/{pattern}/{flags}"),
            Expression::Yield { value, delegate } => {
                if *delegate {
                    format!("yield* {}", self.generate_expr(value))
                } else {
                    format!("yield {}", self.generate_expr(value))
                }
            }
            Expression::Await(value) => format!("await {}", self.generate_expr(value)),
            Expression::JSXElement {
                tag,
                attributes,
                children,
            } => {
                use crate::ir::{Constant, Value};
                let mut attrs = Vec::new();
                for (key, val) in attributes {
                    if key == "..." {
                        // Spread props: `{...obj}`.
                        attrs.push(format!("{{...{}}}", self.generate_expr(val)));
                    } else if let Expression::Value(Value::Constant(Constant::String(s))) = val {
                        // String value → `name="..."` (idiomatic JSX, not `={"..."}`).
                        attrs.push(format!("{key}={s:?}"));
                    } else if matches!(
                        val,
                        Expression::Value(Value::Constant(Constant::Bool(true)))
                    ) {
                        // `name={true}` → shorthand bare `name`.
                        attrs.push(key.clone());
                    } else {
                        attrs.push(format!("{}={{{}}}", key, self.generate_expr(val)));
                    }
                }
                // A Fragment carries an empty tag → `<>...</>`.
                let (open, close) = if tag.is_empty() {
                    (String::new(), String::new())
                } else {
                    (tag.clone(), tag.clone())
                };
                let attr_str = if attrs.is_empty() {
                    String::new()
                } else {
                    format!(" {}", attrs.join(" "))
                };
                if children.is_empty() {
                    if tag.is_empty() {
                        return "<></>".to_string();
                    }
                    format!("<{open}{attr_str} />")
                } else {
                    // A nested element renders inline; any other expression child
                    // (variable, call, string, ...) must be wrapped in `{ }`.
                    let child_str: Vec<String> = children
                        .iter()
                        .map(|c| match c {
                            crate::ir::Expression::JSXElement { .. } => self.generate_expr(c),
                            _ => format!("{{{}}}", self.generate_expr(c)),
                        })
                        .collect();
                    format!("<{open}{attr_str}>{}</{close}>", child_str.join(""))
                }
            }
            Expression::Unknown { opcode, operands } => {
                format!("/* {} {} */", opcode, operands.join(", "))
            }
        }
    }

    pub(super) fn generate_expr_with_parens(
        &self,
        expr: &crate::ir::Expression,
        parent_prec: u8,
    ) -> String {
        // Precedence (higher binds tighter). Forms with no rank are atomic (Value,
        // Member, Call, …) and never need parens as operands of binary ops.
        //
        // Critical case: arrow/function expressions bind *looser* than every
        // binary operator, so `x || (a) => {…}` is a SyntaxError, must emit
        // `x || ((a) => {…})`.
        let needs_parens = match expr {
            crate::ir::Expression::Binary { op, .. } => op.precedence() < parent_prec,
            crate::ir::Expression::Conditional { .. } => parent_prec > 2,
            crate::ir::Expression::Assignment { .. } => parent_prec > 1,
            crate::ir::Expression::Yield { .. } | crate::ir::Expression::Await(_) => {
                parent_prec > 2
            }
            crate::ir::Expression::Function { .. } => parent_prec > 0,
            crate::ir::Expression::Unary { .. } => parent_prec > 15,
            _ => false,
        };
        let s = self.generate_expr(expr);
        if needs_parens {
            format!("({s})")
        } else {
            s
        }
    }

    pub(super) fn join_exprs(&self, exprs: &[crate::ir::Expression]) -> String {
        exprs
            .iter()
            .map(|e| self.generate_expr(e))
            .collect::<Vec<_>>()
            .join(", ")
    }
}

// Escape a template-literal quasi so embedded `` ` `` / `${` / `\` don't break
// the surrounding backticks.
fn escape_template_quasi(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '\\' => {
                out.push('\\');
                out.push('\\');
            }
            '`' => {
                out.push('\\');
                out.push('`');
            }
            '$' if chars.peek() == Some(&'{') => {
                out.push('\\');
                out.push('$');
            }
            _ => out.push(c),
        }
    }
    out
}
