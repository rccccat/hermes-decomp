mod control_flow;
mod esm_boilerplate;
mod esm_classify;
mod esm_descriptors;
mod esm_gen;
mod esm_patterns;
mod expr_gen;
mod format;
mod stmt_gen;

use crate::ir::Statement;
use std::collections::BTreeMap;
use std::sync::Arc;

pub(super) fn is_effectively_empty(stmts: &[Statement]) -> bool {
    stmts.iter().all(|s| match s {
        Statement::Block(inner) => inner.is_empty() || is_effectively_empty(inner),
        Statement::Continue(_) => true,
        _ => false,
    })
}

pub(super) fn is_valid_binding_identifier(name: &str) -> bool {
    crate::util::is_valid_identifier(name) && !crate::constants::is_reserved_word(name)
}

pub(super) fn indent_multiline(s: &str, prefix: &str) -> String {
    let mut lines = s.lines();
    let mut result = String::new();
    if let Some(first) = lines.next() {
        result.push_str(prefix);
        result.push_str(first);
    }
    for line in lines {
        result.push('\n');
        if !line.is_empty() {
            result.push_str(prefix);
        }
        result.push_str(line);
    }
    result
}

// Sanitize a loop variable name: if it's an r10xxx SSA register, use the fallback name.
pub(super) fn sanitize_loop_var(var: &str, fallback: &str) -> String {
    if var.starts_with('r') && var[1..].chars().all(|c| c.is_ascii_digit()) {
        fallback.to_string()
    } else {
        crate::util::sanitize_identifier(var)
    }
}

// Replace all whole-word occurrences of `old` with `new_val` in `text`.
// A word boundary is a non-identifier character (not [a-zA-Z0-9_$]) or start/end of string.
pub(super) fn replace_whole_word(text: &str, old: &str, new_val: &str) -> String {
    if old.is_empty() {
        return text.to_string();
    }
    let mut result = String::with_capacity(text.len());
    let mut remaining = text;
    while let Some(pos) = remaining.find(old) {
        // Check left boundary
        let left_ok = if pos == 0 {
            true
        } else {
            let prev = remaining.as_bytes()[pos - 1];
            !prev.is_ascii_alphanumeric() && prev != b'_' && prev != b'$'
        };
        // Check right boundary
        let after = pos + old.len();
        let right_ok = if after >= remaining.len() {
            true
        } else {
            let next = remaining.as_bytes()[after];
            !next.is_ascii_alphanumeric() && next != b'_' && next != b'$'
        };
        if left_ok && right_ok {
            result.push_str(&remaining[..pos]);
            result.push_str(new_val);
            remaining = &remaining[after..];
        } else {
            result.push_str(&remaining[..pos + old.len()]);
            remaining = &remaining[after..];
        }
    }
    result.push_str(remaining);
    result
}

// Options for code generation.
#[derive(Debug, Clone)]
pub struct CodegenOptions {
    // Indentation string.
    pub indent: String,
    // Include block labels as comments.
    pub include_labels: bool,
}

impl Default for CodegenOptions {
    fn default() -> Self {
        Self {
            indent: "  ".to_string(),
            include_labels: false,
        }
    }
}

impl CodegenOptions {
    pub fn new() -> Self {
        Self::default()
    }
}

// Info about a descriptor object used in Object.defineProperty calls.
pub(super) struct DescriptorInfo {
    // The structurally proven return value from a getter function, if present.
    pub getter_return: Option<crate::ir::Expression>,
    // The direct "value" property, if present.
    pub value_prop: Option<crate::ir::Expression>,
}

pub(super) enum DescriptorValue {
    Data(crate::ir::Expression),
    Getter(crate::ir::Expression),
}

// Classification of an IR statement for ESM output generation.
pub(super) enum EsmClassification {
    // Statement resolves to an ESM export (e.g. `export const x = ...`)
    Export(String),
    // Boilerplate that should be removed from output
    Skip,
    // Regular code to keep in the module body
    Body,
}

// Code generator.
pub struct Codegen {
    pub(super) options: CodegenOptions,
    pub(super) indent_level: usize,
    pub(super) import_map: Option<BTreeMap<u32, String>>,
    // When true, generate ESM-style output for module factories.
    pub(super) esm_mode: bool,
    // Module dependency index -> name map (used in ESM mode to resolve require IDs).
    pub(super) dep_names: Option<BTreeMap<u32, String>>,
    // Absolute Metro module ID -> name map.
    pub(super) absolute_dep_names: Option<BTreeMap<u32, String>>,
    // Parameter roles for the current Metro factory.
    pub(super) factory_roles: crate::analysis::metro::registry::FactoryRoles,
    // Pre-rendered inline function bodies (function_id -> complete function expression string).
    pub(super) inline_bodies: Arc<BTreeMap<u32, String>>,
    // Structurally proven direct return values for tiny getter functions.
    pub(super) inline_returns: Arc<BTreeMap<u32, crate::ir::Value>>,
    // A bare `Object.defineProperty` is trusted only when the module has no
    // top-level binding that can shadow the global Object constructor.
    pub(super) object_builtin_shadowed: bool,
}

impl Codegen {
    pub fn new(options: CodegenOptions) -> Self {
        Codegen {
            options,
            indent_level: 0,
            import_map: None,
            esm_mode: false,
            dep_names: None,
            absolute_dep_names: None,
            factory_roles: crate::analysis::metro::registry::FactoryRoles::standard(),
            inline_bodies: Arc::new(BTreeMap::new()),
            inline_returns: Arc::new(BTreeMap::new()),
            object_builtin_shadowed: false,
        }
    }

    pub fn with_imports(mut self, imports: BTreeMap<u32, String>) -> Self {
        self.import_map = Some(imports);
        self
    }

    pub fn with_esm_mode(mut self, dep_names: BTreeMap<u32, String>) -> Self {
        self.esm_mode = true;
        self.absolute_dep_names = Some(dep_names.clone());
        self.dep_names = Some(dep_names);
        self
    }

    pub fn with_esm_mode_and_roles(
        mut self,
        dep_names: BTreeMap<u32, String>,
        roles: crate::analysis::metro::registry::FactoryRoles,
    ) -> Self {
        self.esm_mode = true;
        self.dep_names = Some(dep_names);
        self.factory_roles = roles;
        self
    }

    pub fn with_absolute_dep_names(mut self, names: BTreeMap<u32, String>) -> Self {
        self.absolute_dep_names = Some(names);
        self
    }

    pub(super) fn is_exports_expr(&self, expression: &crate::ir::Expression) -> bool {
        match expression {
            crate::ir::Expression::Value(crate::ir::Value::Parameter(index)) => {
                *index == self.factory_roles.exports_idx
            }
            crate::ir::Expression::Value(crate::ir::Value::Variable(name)) => {
                self.factory_roles.is_exports_param(name)
            }
            _ => false,
        }
    }

    pub(super) fn is_module_expr(&self, expression: &crate::ir::Expression) -> bool {
        match expression {
            crate::ir::Expression::Value(crate::ir::Value::Parameter(index)) => {
                *index == self.factory_roles.module_idx
            }
            crate::ir::Expression::Value(crate::ir::Value::Variable(name)) => {
                self.factory_roles.is_module_param(name)
            }
            _ => false,
        }
    }

    pub(super) fn is_module_exports_expr(&self, expression: &crate::ir::Expression) -> bool {
        use crate::ir::{Expression, PropertyKey};

        matches!(
            expression,
            Expression::Member {
                object,
                property: PropertyKey::Ident(property) | PropertyKey::String(property),
                ..
            } if property == "exports" && self.is_module_expr(object)
        )
    }

    pub(super) fn is_export_container_expr(&self, expression: &crate::ir::Expression) -> bool {
        self.is_exports_expr(expression) || self.is_module_exports_expr(expression)
    }

    pub(super) fn is_require_expr(&self, expression: &crate::ir::Expression) -> bool {
        match expression {
            crate::ir::Expression::Value(crate::ir::Value::Parameter(index)) => {
                *index == self.factory_roles.require_idx
            }
            crate::ir::Expression::Value(crate::ir::Value::Variable(name)) => {
                self.factory_roles.is_require_param(name)
            }
            _ => false,
        }
    }

    pub(super) fn is_deps_expr(&self, expression: &crate::ir::Expression) -> bool {
        match expression {
            crate::ir::Expression::Value(crate::ir::Value::Parameter(index)) => {
                self.factory_roles.deps_idx == Some(*index)
            }
            crate::ir::Expression::Value(crate::ir::Value::Variable(name)) => {
                self.factory_roles.is_deps_param(name)
            }
            _ => false,
        }
    }

    pub(super) fn is_define_property_expr(&self, expression: &crate::ir::Expression) -> bool {
        use crate::ir::{Expression, PropertyKey, Value};

        let Expression::Member {
            object, property, ..
        } = expression
        else {
            return false;
        };
        if !matches!(
            property,
            PropertyKey::Ident(name) | PropertyKey::String(name) if name == "defineProperty"
        ) {
            return false;
        }

        match object.as_ref() {
            Expression::Value(Value::Variable(name)) => {
                name == "Object" && !self.object_builtin_shadowed
            }
            Expression::Member {
                object, property, ..
            } => {
                matches!(
                    property,
                    PropertyKey::Ident(name) | PropertyKey::String(name) if name == "Object"
                ) && matches!(object.as_ref(), Expression::Value(Value::Global))
            }
            _ => false,
        }
    }

    pub fn with_inline_bodies(mut self, bodies: Arc<BTreeMap<u32, String>>) -> Self {
        self.inline_bodies = bodies;
        self
    }

    pub fn with_inline_returns(mut self, returns: Arc<BTreeMap<u32, crate::ir::Value>>) -> Self {
        self.inline_returns = returns;
        self
    }

    // Generate code for a list of statements.
    pub fn generate_statements(&mut self, statements: &[Statement]) -> String {
        let mut output = String::new();
        for stmt in statements {
            output.push_str(&self.generate_stmt(stmt));
        }
        output
    }

    pub(super) fn current_indent(&self) -> String {
        self.options.indent.repeat(self.indent_level)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{Constant, Expression, FunctionId, ObjectProperty, PropertyKey, Value};

    #[test]
    fn test_simple_codegen() {
        let stmts = vec![
            Statement::let_stmt("x", Expression::constant(Constant::Integer(42))),
            Statement::Return(Some(Expression::Value(crate::ir::Value::Register(0)))),
        ];

        let mut codegen = Codegen::new(CodegenOptions::new());
        let output = codegen.generate_statements(&stmts);

        assert!(output.contains("let x = 42;"));
        assert!(output.contains("return r0;"));
    }

    #[test]
    fn test_if_codegen() {
        let stmts = vec![Statement::If {
            condition: Expression::Value(crate::ir::Value::Register(0)),
            then_body: vec![Statement::Return(Some(Expression::constant(
                Constant::Integer(1),
            )))],
            else_body: vec![Statement::Return(Some(Expression::constant(
                Constant::Integer(0),
            )))],
        }];

        let mut codegen = Codegen::new(CodegenOptions::new());
        let output = codegen.generate_statements(&stmts);

        assert!(output.contains("if (r0)"));
        assert!(output.contains("return 1;"));
        assert!(output.contains("return 0;"));
    }
    #[test]
    fn test_require_import_comment() {
        // require(5) with import_map { 5 -> "react-native" } should add /* react-native */
        let mut imports = BTreeMap::new();
        imports.insert(5u32, "react-native".to_string());

        let codegen = Codegen::new(CodegenOptions::new()).with_imports(imports);
        let expr = Expression::call(
            Expression::Value(crate::ir::Value::Variable("require".into())),
            vec![
                Expression::constant(Constant::Undefined),
                Expression::constant(Constant::Integer(5)),
            ],
        );
        let result = codegen.generate_expr(&expr);
        assert!(
            result.contains("/* react-native */"),
            "Expected import comment, got: {}",
            result
        );
    }

    #[test]
    fn test_for_of_uses_generate_expr() {
        let stmts = vec![Statement::ForOf {
            variable: "item".into(),
            iterable: Expression::call(
                Expression::Value(crate::ir::Value::Variable("require".into())),
                vec![
                    Expression::constant(Constant::Undefined),
                    Expression::constant(Constant::Integer(3)),
                ],
            ),
            body: vec![Statement::Comment("body".into())],
        }];

        let mut imports = BTreeMap::new();
        imports.insert(3u32, "utils".to_string());
        let mut codegen = Codegen::new(CodegenOptions::new()).with_imports(imports);
        let output = codegen.generate_statements(&stmts);
        // ForOf should use generate_expr for iterable, which injects import comments
        assert!(
            output.contains("/* utils */"),
            "ForOf should use generate_expr for iterable, got: {}",
            output
        );
    }

    #[test]
    fn test_switch_uses_generate_expr() {
        let stmts = vec![Statement::Switch {
            discriminant: Expression::Value(crate::ir::Value::Variable("x".into())),
            cases: vec![(
                Expression::constant(Constant::Integer(1)),
                vec![Statement::Return(Some(Expression::constant(
                    Constant::Integer(42),
                )))],
            )],
            default: None,
        }];

        let mut codegen = Codegen::new(CodegenOptions::new());
        let output = codegen.generate_statements(&stmts);
        assert!(output.contains("switch (x)"), "got: {}", output);
        assert!(output.contains("case 1:"), "got: {}", output);
        assert!(output.contains("return 42;"), "got: {}", output);
    }

    #[test]
    fn test_class_super_uses_generate_expr() {
        let stmts = vec![Statement::Class {
            name: "MyClass".into(),
            super_class: Some(Expression::Value(crate::ir::Value::Variable(
                "BaseClass".into(),
            ))),
            constructor: None,
            methods: vec![],
        }];

        let mut codegen = Codegen::new(CodegenOptions::new());
        let output = codegen.generate_statements(&stmts);
        assert!(
            output.contains("class MyClass extends BaseClass"),
            "got: {}",
            output
        );
    }

    #[test]
    fn test_assign_target_member() {
        let codegen = Codegen::new(CodegenOptions::new());
        let target = crate::ir::AssignTarget::Member {
            object: Expression::Value(crate::ir::Value::Variable("obj".into())),
            property: "prop".into(),
        };
        let result = codegen.generate_assign_target(&target);
        assert_eq!(result, "obj.prop");
    }

    #[test]
    fn inline_arrow_callee_is_parenthesized() {
        let callee = Expression::Function {
            id: FunctionId(99),
            name: None,
            is_arrow: true,
            is_async: false,
            is_generator: false,
        };
        let expression = Expression::call(
            callee,
            vec![Expression::Value(Value::Variable("Component".into()))],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_inline_bodies(Arc::new(BTreeMap::from([(
                99,
                "(Component) => Component".to_string(),
            )])))
            .generate_expr(&expression);

        assert_eq!(output, "((Component) => Component)(Component)");
    }

    #[test]
    fn missing_function_body_uses_valid_placeholder() {
        let expression = Expression::Function {
            id: FunctionId(2210),
            name: None,
            is_arrow: false,
            is_async: false,
            is_generator: false,
        };
        let output = Codegen::new(CodegenOptions::new()).generate_expr(&expression);

        assert_eq!(output, "/* F2210 */ function() { /* compiled code */ }");
    }

    #[test]
    fn arrow_after_logical_or_is_parenthesized() {
        // `x || (arg0) => {…}` is a SyntaxError; need `x || ((arg0) => …)`.
        use crate::ir::{FunctionId, Value};
        let codegen = Codegen::new(CodegenOptions::new());
        let arrow = Expression::Function {
            id: FunctionId(99),
            name: None,
            is_arrow: true,
            is_async: false,
            is_generator: false,
        };
        let expr = Expression::Binary {
            op: crate::ir::BinaryOp::LogicalOr,
            left: Box::new(Expression::Value(Value::Variable("x".into()))),
            right: Box::new(arrow),
        };
        let out = codegen.generate_expr(&expr);
        assert!(
            out.contains("|| ((") || out.contains("|| (() =>"),
            "arrow RHS of || must be parenthesized, got: {out}"
        );
        // Must not be the bare invalid form `x || () =>`
        assert!(
            !out.contains("|| () =>") && !out.contains("|| (arg"),
            "unparenthesized arrow after || is invalid JS: {out}"
        );
    }

    #[test]
    fn template_quasi_escapes_inner_backticks() {
        let codegen = Codegen::new(CodegenOptions::new());
        let expr = Expression::TemplateLiteral {
            quasis: vec!["warn: `nested` ".into(), "".into()],
            expressions: vec![Expression::Value(crate::ir::Value::Variable("x".into()))],
        };
        let out = codegen.generate_expr(&expr);
        assert!(
            out.contains("\\`nested\\`"),
            "inner backticks must be escaped, got: {out}"
        );
        assert!(out.starts_with('`') && out.ends_with('`'), "got: {out}");
        assert!(out.contains("${x}"), "got: {out}");
    }

    #[test]
    fn test_assign_target_destructuring_array() {
        let codegen = Codegen::new(CodegenOptions::new());
        let target = crate::ir::AssignTarget::DestructuringArray(vec![
            Some((crate::ir::AssignTarget::Variable("a".into()), None)),
            None,
            Some((crate::ir::AssignTarget::Variable("b".into()), None)),
        ]);
        let result = codegen.generate_assign_target(&target);
        assert_eq!(result, "[a, , b]");
    }

    #[test]
    fn test_esm_preserves_require_binding() {
        let stmts = vec![Statement::let_stmt(
            "React",
            Expression::call(
                Expression::Value(crate::ir::Value::Variable("require".into())),
                vec![
                    Expression::constant(Constant::Undefined),
                    Expression::constant(Constant::Integer(0)),
                ],
            ),
        )];

        let mut dep_names = BTreeMap::new();
        dep_names.insert(0u32, "react".to_string());

        let mut codegen = Codegen::new(CodegenOptions::new()).with_esm_mode(dep_names);
        let output = codegen.generate_esm_module(&stmts, 42, Some("my-module"));
        assert!(
            output.contains("let React = require(\"react\");"),
            "{output}"
        );
        assert!(!output.contains("import "), "{output}");
        assert!(
            output.contains("// Module 42 (my-module)"),
            "Expected header, got: {}",
            output
        );
    }

    #[test]
    fn test_esm_export_from_assign() {
        // exports.default = value should become `export default value`
        let stmts = vec![Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(crate::ir::Value::Variable("exports".into())),
                property: "default".into(),
            },
            value: Expression::Value(crate::ir::Value::Variable("MyComponent".into())),
        }];

        let mut codegen = Codegen::new(CodegenOptions::new()).with_esm_mode(BTreeMap::new());
        let output = codegen.generate_esm_module(&stmts, 10, Some("my-component"));
        assert!(
            output.contains("export default MyComponent"),
            "Expected export, got: {}",
            output
        );
    }

    #[test]
    fn test_esm_skip_esmodule_boilerplate() {
        // Assignments containing __esModule should be skipped
        let stmts = vec![
            Statement::Assign {
                target: crate::ir::AssignTarget::Member {
                    object: Expression::Value(crate::ir::Value::Variable("exports".into())),
                    property: "__esModule".into(),
                },
                value: Expression::constant(Constant::Bool(true)),
            },
            Statement::Return(None),
        ];

        let mut codegen = Codegen::new(CodegenOptions::new()).with_esm_mode(BTreeMap::new());
        let output = codegen.generate_esm_module(&stmts, 1, None);
        // Should NOT contain __esModule or return
        assert!(
            !output.contains("__esModule"),
            "Expected skip, got: {}",
            output
        );
        assert!(
            !output.contains("return"),
            "Expected skip return, got: {}",
            output
        );
    }

    #[test]
    fn test_esm_named_export() {
        // exports.foo = bar -> export const foo = bar
        let stmts = vec![Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(crate::ir::Value::Variable("exports".into())),
                property: "loginWithToken".into(),
            },
            value: Expression::Value(crate::ir::Value::Variable("fn42".into())),
        }];

        let mut codegen = Codegen::new(CodegenOptions::new()).with_esm_mode(BTreeMap::new());
        let output = codegen.generate_esm_module(&stmts, 5, Some("auth"));
        assert!(
            output.contains("export const loginWithToken = fn42"),
            "Expected named export, got: {}",
            output
        );
    }

    #[test]
    fn test_esm_uses_inferred_factory_roles() {
        let statements = [Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(Value::Variable("arg5".into())),
                property: "modern".into(),
            },
            value: Expression::constant(Constant::Integer(1)),
        }];
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode_and_roles(
                BTreeMap::new(),
                crate::analysis::metro::FactoryRoles::from_param_count(7),
            )
            .generate_esm_module(&statements, 1, None);

        assert!(output.contains("export const modern = 1;"), "{output}");
    }

    #[test]
    fn test_esm_keeps_distinct_equal_body_closures() {
        let exported_function = |name: &str, id| Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(Value::Variable("exports".into())),
                property: name.into(),
            },
            value: Expression::Function {
                id: FunctionId(id),
                name: Some(name.into()),
                is_arrow: false,
                is_async: false,
                is_generator: false,
            },
        };
        let bodies = Arc::new(BTreeMap::from([
            (1, "() => 1".to_string()),
            (2, "() => 1".to_string()),
        ]));
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .with_inline_bodies(bodies)
            .generate_esm_module(
                &[exported_function("date", 1), exported_function("time", 2)],
                1,
                None,
            );

        assert!(output.contains("export const date = () => 1;"), "{output}");
        assert!(output.contains("export const time = () => 1;"), "{output}");
    }

    #[test]
    fn test_esm_duplicate_named_export_fails_closed() {
        let assignment = |value| Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(Value::Variable("exports".into())),
                property: "value".into(),
            },
            value: Expression::constant(Constant::Integer(value)),
        };
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[assignment(1), assignment(2)], 1, None);

        assert!(output.contains("exports.value = 1;"), "{output}");
        assert!(output.contains("exports.value = 2;"), "{output}");
        assert!(!output.contains("export const value"), "{output}");
    }

    #[test]
    fn test_esm_undefined_export_is_only_removed_before_a_real_value() {
        let assignment = |value| Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(Value::Variable("exports".into())),
                property: "value".into(),
            },
            value,
        };

        let sole = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[assignment(Expression::constant(Constant::Undefined))],
                1,
                None,
            );
        assert!(sole.contains("export const value = undefined;"), "{sole}");

        let initialized = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    assignment(Expression::constant(Constant::Undefined)),
                    assignment(Expression::constant(Constant::Integer(1))),
                ],
                1,
                None,
            );
        assert_eq!(
            initialized.matches("export const value").count(),
            1,
            "{initialized}"
        );
        assert!(
            initialized.contains("export const value = 1;"),
            "{initialized}"
        );
        assert!(!initialized.contains("exports.value"), "{initialized}");

        let overwritten_with_undefined = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    assignment(Expression::constant(Constant::Integer(1))),
                    assignment(Expression::constant(Constant::Undefined)),
                ],
                1,
                None,
            );
        assert!(
            overwritten_with_undefined.contains("exports.value = 1;"),
            "{overwritten_with_undefined}"
        );
        assert!(
            overwritten_with_undefined.contains("exports.value = undefined;"),
            "{overwritten_with_undefined}"
        );
        assert!(
            !overwritten_with_undefined.contains("export const value"),
            "{overwritten_with_undefined}"
        );
    }

    #[test]
    fn test_esm_exports_structurally_mirrored_live_binding() {
        let exports = Expression::Value(Value::Variable("exports".into()));
        let export_write = |value| Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: exports.clone(),
                property: "Enum".into(),
            },
            value,
        };
        let object = Expression::Value(Value::Variable("obj".into()));
        let statements = [
            export_write(Expression::constant(Constant::Undefined)),
            Statement::let_stmt("Enum", Expression::member(exports.clone(), "Enum")),
            Statement::If {
                condition: Expression::Value(Value::Variable("missing".into())),
                then_body: vec![
                    Statement::const_stmt("obj", Expression::Object { properties: vec![] }),
                    export_write(object.clone()),
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Variable("Enum".into()),
                        value: object,
                    },
                ],
                else_body: vec![],
            },
        ];

        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&statements, 1, None);

        assert!(output.contains("export { Enum };"), "{output}");
        assert_eq!(output.matches("export { Enum };").count(), 1, "{output}");
        assert!(output.contains("exports.Enum = obj;"), "{output}");
        assert!(!output.contains("export const Enum"), "{output}");
    }

    #[test]
    fn test_esm_rejects_unmirrored_live_binding_guess() {
        let exports = Expression::Value(Value::Variable("exports".into()));
        let statements = [
            Statement::let_stmt("Enum", Expression::member(exports.clone(), "Enum")),
            Statement::If {
                condition: Expression::Value(Value::Variable("missing".into())),
                then_body: vec![Statement::Assign {
                    target: crate::ir::AssignTarget::Member {
                        object: exports,
                        property: "Enum".into(),
                    },
                    value: Expression::Value(Value::Variable("obj".into())),
                }],
                else_body: vec![],
            },
        ];

        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&statements, 1, None);

        assert!(!output.contains("export { Enum };"), "{output}");
        assert!(output.contains("exports.Enum = obj;"), "{output}");
    }

    #[test]
    fn test_esm_live_binding_mirror_rejects_repeated_evaluation() {
        let exports = Expression::Value(Value::Variable("exports".into()));
        let value = Expression::call(
            Expression::Value(Value::Variable("makeObject".into())),
            vec![],
        );
        let statements = [
            Statement::let_stmt("Enum", Expression::member(exports.clone(), "Enum")),
            Statement::If {
                condition: Expression::Value(Value::Variable("missing".into())),
                then_body: vec![
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: exports,
                            property: "Enum".into(),
                        },
                        value: value.clone(),
                    },
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Variable("Enum".into()),
                        value,
                    },
                ],
                else_body: vec![],
            },
        ];

        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&statements, 1, None);

        assert!(!output.contains("export { Enum };"), "{output}");
    }

    #[test]
    fn test_esm_binding_collision_fails_closed_without_text_rewrite() {
        let export = |value: &str| Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(Value::Variable("exports".into())),
                property: "value".into(),
            },
            value: Expression::Value(Value::Variable(value.into())),
        };
        let collision = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt("value", Expression::constant(Constant::Integer(1))),
                    export("other"),
                ],
                1,
                None,
            );
        assert!(collision.contains("exports.value = other;"), "{collision}");
        assert!(!collision.contains("export const value"), "{collision}");

        let existing = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt("value", Expression::constant(Constant::Integer(1))),
                    export("value"),
                ],
                1,
                None,
            );
        assert!(existing.contains("export { value };"), "{existing}");

        let unbound = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[export("value")], 1, None);
        assert!(
            unbound.contains("Unresolved unbound export reference"),
            "{unbound}"
        );
        assert!(!unbound.contains("export { value };"), "{unbound}");

        let sanitized = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt("a-b", Expression::constant(Constant::Integer(1))),
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("exports".into())),
                            property: "a_b".into(),
                        },
                        value: Expression::Value(Value::Variable("a-b".into())),
                    },
                ],
                1,
                None,
            );
        assert!(sanitized.contains("let a_b = 1;"), "{sanitized}");
        assert!(sanitized.contains("export { a_b };"), "{sanitized}");
        assert!(!sanitized.contains("export const a_b"), "{sanitized}");
    }

    #[test]
    fn test_esm_distinguishes_exports_property_from_module_exports() {
        let named = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[Statement::Assign {
                    target: crate::ir::AssignTarget::Member {
                        object: Expression::Value(Value::Variable("exports".into())),
                        property: "exports".into(),
                    },
                    value: Expression::Value(Value::Variable("namedValue".into())),
                }],
                1,
                None,
            );
        assert!(
            named.contains("export const exports = namedValue;"),
            "{named}"
        );

        let default = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[Statement::Assign {
                    target: crate::ir::AssignTarget::Member {
                        object: Expression::Value(Value::Variable("module".into())),
                        property: "exports".into(),
                    },
                    value: Expression::Value(Value::Variable("defaultValue".into())),
                }],
                1,
                None,
            );
        assert!(
            default.contains("export default defaultValue;"),
            "{default}"
        );

        let module_exports = Expression::member(
            Expression::Value(Value::Variable("module".into())),
            "exports",
        );
        let with_marker = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: module_exports.clone(),
                            property: "default".into(),
                        },
                        value: module_exports,
                    },
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("module".into())),
                            property: "exports".into(),
                        },
                        value: Expression::Value(Value::Variable("defaultValue".into())),
                    },
                ],
                1,
                None,
            );
        assert!(
            with_marker.contains("export default defaultValue;")
                && !with_marker.contains("Unresolved duplicate export"),
            "{with_marker}"
        );
    }

    #[test]
    fn test_esm_supports_named_exports_on_module_exports() {
        let module_exports = Expression::member(
            Expression::Value(Value::Variable("module".into())),
            "exports",
        );
        let assignment = Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: module_exports.clone(),
                property: "named".into(),
            },
            value: Expression::constant(Constant::Integer(1)),
        };
        let define_property = Statement::Expr(Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                module_exports,
                Expression::constant(Constant::String("defined".into())),
                Expression::Object {
                    properties: vec![ObjectProperty {
                        key: PropertyKey::Ident("value".into()),
                        value: Expression::constant(Constant::Integer(2)),
                    }],
                },
            ],
        ));
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[assignment, define_property], 1, None);

        assert!(output.contains("export const named = 1;"), "{output}");
        assert!(output.contains("export const defined = 2;"), "{output}");
    }

    #[test]
    fn test_esm_preserves_statement_order() {
        let call = |name: &str| {
            Statement::Expr(Expression::call(
                Expression::Value(Value::Variable(name.into())),
                Vec::new(),
            ))
        };
        let export = Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object: Expression::Value(Value::Variable("exports".into())),
                property: "value".into(),
            },
            value: Expression::constant(Constant::Integer(1)),
        };
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[call("before"), export, call("after")], 1, None);

        let before = output.find("before()").unwrap();
        let exported = output.find("export const value").unwrap();
        let after = output.find("after()").unwrap();
        assert!(before < exported && exported < after, "{output}");
    }

    #[test]
    fn test_esm_detached_exports_alias_fails_closed() {
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("exports".into())),
                            property: "named".into(),
                        },
                        value: Expression::constant(Constant::Integer(1)),
                    },
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("module".into())),
                            property: "exports".into(),
                        },
                        value: Expression::Value(Value::Variable("replacement".into())),
                    },
                ],
                1,
                None,
            );

        assert!(output.contains("exports.named = 1;"), "{output}");
        assert!(!output.contains("export const named"), "{output}");
        assert!(output.contains("export default replacement;"), "{output}");

        let rebound = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Variable("exports".into()),
                        value: Expression::Value(Value::Variable("replacement".into())),
                    },
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("exports".into())),
                            property: "named".into(),
                        },
                        value: Expression::constant(Constant::Integer(1)),
                    },
                ],
                2,
                None,
            );
        assert!(rebound.contains("exports.named = 1;"), "{rebound}");
        assert!(!rebound.contains("export const named"), "{rebound}");
    }

    #[test]
    fn test_esm_detached_alias_does_not_hide_authoritative_module_exports_write() {
        let module_exports = Expression::member(
            Expression::Value(Value::Variable("module".into())),
            "exports",
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("module".into())),
                            property: "exports".into(),
                        },
                        value: Expression::Value(Value::Variable("replacement".into())),
                    },
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("exports".into())),
                            property: "named".into(),
                        },
                        value: Expression::constant(Constant::Integer(1)),
                    },
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: module_exports,
                            property: "named".into(),
                        },
                        value: Expression::constant(Constant::Integer(2)),
                    },
                ],
                1,
                None,
            );

        assert!(output.contains("exports.named = 1;"), "{output}");
        assert!(output.contains("export const named = 2;"), "{output}");
    }

    #[test]
    fn test_esm_assignment_and_define_property_duplicate_fail_closed() {
        let descriptor = Expression::Object {
            properties: vec![ObjectProperty {
                key: PropertyKey::Ident("value".into()),
                value: Expression::constant(Constant::Integer(2)),
            }],
        };
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("value".into())),
                Expression::Value(Value::Variable("descriptor".into())),
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("exports".into())),
                            property: "value".into(),
                        },
                        value: Expression::constant(Constant::Integer(1)),
                    },
                    Statement::let_stmt("descriptor", descriptor),
                    Statement::Expr(define_property),
                ],
                1,
                None,
            );

        assert!(output.contains("exports.value = 1;"), "{output}");
        assert!(output.contains("descriptor"), "{output}");
        assert!(output.contains("defineProperty"), "{output}");
        assert!(!output.contains("export const value"), "{output}");
    }

    #[test]
    fn test_esm_dynamic_define_property_name_fails_closed() {
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::Value(Value::Variable("runtimeName".into())),
                Expression::Object {
                    properties: vec![ObjectProperty {
                        key: PropertyKey::Ident("value".into()),
                        value: Expression::constant(Constant::Integer(1)),
                    }],
                },
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[Statement::Expr(define_property)], 1, None);

        assert!(output.contains("defineProperty"), "{output}");
        assert!(!output.contains("export const runtimeName"), "{output}");
    }

    #[test]
    fn test_esm_untrusted_define_property_callee_fails_closed() {
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("custom".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("value".into())),
                Expression::Object {
                    properties: vec![ObjectProperty {
                        key: PropertyKey::Ident("value".into()),
                        value: Expression::constant(Constant::Integer(1)),
                    }],
                },
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[Statement::Expr(define_property)], 1, None);

        assert!(output.contains("custom.defineProperty"), "{output}");
        assert!(!output.contains("export const value"), "{output}");
    }

    #[test]
    fn test_esm_shadowed_object_define_property_fails_closed() {
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("value".into())),
                Expression::Object {
                    properties: vec![ObjectProperty {
                        key: PropertyKey::Ident("value".into()),
                        value: Expression::constant(Constant::Integer(1)),
                    }],
                },
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt(
                        "Object",
                        Expression::Value(Value::Variable("custom".into())),
                    ),
                    Statement::Expr(define_property),
                ],
                1,
                None,
            );

        assert!(output.contains("Object.defineProperty"), "{output}");
        assert!(!output.contains("export const value"), "{output}");
    }

    #[test]
    fn test_esm_invalid_binding_exports_fail_closed_with_valid_syntax() {
        for property in ["not-valid", "interface", "arguments"] {
            let output = Codegen::new(CodegenOptions::new())
                .with_esm_mode(BTreeMap::new())
                .generate_esm_module(
                    &[Statement::Assign {
                        target: crate::ir::AssignTarget::Member {
                            object: Expression::Value(Value::Variable("exports".into())),
                            property: property.into(),
                        },
                        value: Expression::constant(Constant::Integer(1)),
                    }],
                    1,
                    None,
                );

            assert!(output.contains("exports"), "{property}: {output}");
            assert!(!output.contains("export const"), "{property}: {output}");
        }
    }

    #[test]
    fn test_esm_unresolved_define_property_fails_closed() {
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("missing".into())),
                Expression::Object {
                    properties: Vec::new(),
                },
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(&[Statement::Expr(define_property)], 1, None);

        assert!(output.contains("defineProperty"), "{output}");
        assert!(
            !output.contains("export const missing = undefined"),
            "{output}"
        );
    }

    #[test]
    fn test_esm_reassigned_descriptor_fails_closed() {
        let descriptor = |value| Expression::Object {
            properties: vec![ObjectProperty {
                key: PropertyKey::Ident("value".into()),
                value: Expression::constant(Constant::Integer(value)),
            }],
        };
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("selected".into())),
                Expression::Value(Value::Variable("descriptor".into())),
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt("descriptor", descriptor(1)),
                    Statement::Expr(define_property),
                    Statement::Assign {
                        target: crate::ir::AssignTarget::Variable("descriptor".into()),
                        value: descriptor(2),
                    },
                ],
                1,
                None,
            );

        assert!(output.contains("defineProperty"), "{output}");
        assert!(!output.contains("export const selected"), "{output}");
    }

    #[test]
    fn test_esm_distinguishes_exports_parameter_from_local_object() {
        let statements = [
            Statement::Assign {
                target: crate::ir::AssignTarget::Member {
                    object: Expression::Value(Value::Variable("EnumObject".into())),
                    property: "A".into(),
                },
                value: Expression::constant(Constant::Integer(1)),
            },
            Statement::Assign {
                target: crate::ir::AssignTarget::Member {
                    object: Expression::Value(Value::Parameter(5)),
                    property: "flag".into(),
                },
                value: Expression::constant(Constant::Integer(2)),
            },
        ];
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode_and_roles(
                BTreeMap::new(),
                crate::analysis::metro::FactoryRoles::from_param_count(7),
            )
            .generate_esm_module(&statements, 1, None);

        assert!(output.contains("EnumObject.A = 1;"), "{output}");
        assert!(output.contains("export const flag = 2;"), "{output}");
        assert!(!output.contains("export const A"), "{output}");
    }

    #[test]
    fn test_esm_resolves_define_property_from_direct_return_ir() {
        let descriptor = Expression::Object {
            properties: vec![ObjectProperty {
                key: PropertyKey::Ident("get".into()),
                value: Expression::Function {
                    id: FunctionId(7),
                    name: Some("get".into()),
                    is_arrow: false,
                    is_async: false,
                    is_generator: false,
                },
            }],
        };
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("selected".into())),
                descriptor,
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .with_inline_returns(Arc::new(BTreeMap::from([(
                7,
                Value::Variable("shared".into()),
            )])))
            .generate_esm_module(
                &[
                    Statement::let_stmt("shared", Expression::constant(Constant::Integer(1))),
                    Statement::Expr(define_property.clone()),
                ],
                1,
                None,
            );

        assert!(
            output.contains("export { shared as selected };"),
            "{output}"
        );

        let unsafe_output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .with_inline_returns(Arc::new(BTreeMap::from([(7, Value::Register(0))])))
            .generate_esm_module(&[Statement::Expr(define_property)], 1, None);
        assert!(unsafe_output.contains("defineProperty"), "{unsafe_output}");
        assert!(
            !unsafe_output.contains("export const selected"),
            "{unsafe_output}"
        );
    }

    #[test]
    fn test_esm_descriptor_value_is_not_evaluated_twice() {
        let descriptor = Expression::Object {
            properties: vec![ObjectProperty {
                key: PropertyKey::Ident("value".into()),
                value: Expression::call(
                    Expression::Value(Value::Variable("load".into())),
                    Vec::new(),
                ),
            }],
        };
        let define_property = Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("Object".into())),
                "defineProperty",
            ),
            vec![
                Expression::Value(Value::Variable("exports".into())),
                Expression::constant(Constant::String("selected".into())),
                Expression::Value(Value::Variable("descriptor".into())),
            ],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt("descriptor", descriptor),
                    Statement::Expr(define_property),
                ],
                1,
                None,
            );

        assert_eq!(output.matches("load()").count(), 1, "{output}");
        assert!(
            output.contains("export const selected = descriptor.value;"),
            "{output}"
        );
    }

    #[test]
    fn test_esm_does_not_treat_arbitrary_calls_as_require() {
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::from([(0, "dependency".to_string())]))
            .generate_esm_module(
                &[Statement::let_stmt(
                    "result",
                    Expression::call(
                        Expression::Value(Value::Variable("other".into())),
                        vec![Expression::constant(Constant::Integer(0))],
                    ),
                )],
                1,
                None,
            );

        assert!(output.contains("other(0)"), "{output}");
        assert!(!output.contains("import "), "{output}");
    }

    #[test]
    fn test_esm_keeps_absolute_and_indexed_dependency_names_separate() {
        let codegen = Codegen::new(CodegenOptions::new())
            .with_esm_mode_and_roles(
                BTreeMap::from([(0, "indexed".to_string())]),
                crate::analysis::metro::FactoryRoles::from_param_count(7),
            )
            .with_absolute_dep_names(BTreeMap::from([(7, "absolute".to_string())]));
        let require = |argument| {
            Expression::call(
                Expression::Value(Value::Variable("require".into())),
                vec![argument],
            )
        };

        assert_eq!(
            codegen.resolve_require_module(&require(Expression::constant(Constant::Integer(7)))),
            Some("absolute".to_string())
        );
        assert_eq!(
            codegen.resolve_require_module(&require(Expression::index(
                Expression::Value(Value::Variable("dependencyMap".into())),
                Expression::constant(Constant::Integer(0)),
            ))),
            Some("indexed".to_string())
        );
        assert_eq!(
            codegen.resolve_require_module(&require(Expression::index(
                Expression::Value(Value::Variable("notDependencyMap".into())),
                Expression::constant(Constant::Integer(0)),
            ))),
            None
        );
        assert_eq!(
            codegen.resolve_require_module(&require(Expression::constant(Constant::Integer(-1)))),
            None
        );
        assert_eq!(
            codegen.resolve_require_module(&require(Expression::index(
                Expression::Value(Value::Variable("dependencyMap".into())),
                Expression::constant(Constant::Integer(-1)),
            ))),
            None
        );
        assert_eq!(
            Codegen::extract_array_index(&Expression::Member {
                object: Box::new(Expression::Value(Value::Variable("dependencyMap".into()))),
                property: PropertyKey::Index(-1),
                optional: false,
            }),
            None
        );
    }

    #[test]
    fn test_esm_does_not_guess_object_iteration_is_reexport() {
        let require = Expression::call(
            Expression::Value(Value::Variable("require".into())),
            vec![Expression::constant(Constant::Integer(0))],
        );
        let keys = Expression::call(
            Expression::member(Expression::Value(Value::Variable("Object".into())), "keys"),
            vec![Expression::Value(Value::Variable("source".into()))],
        );
        let for_each = Expression::call(
            Expression::member(Expression::Value(Value::Variable("keys".into())), "forEach"),
            vec![Expression::Value(Value::Variable("visit".into()))],
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::from([(0, "dependency".to_string())]))
            .generate_esm_module(
                &[
                    Statement::let_stmt("source", require),
                    Statement::let_stmt("keys", keys),
                    Statement::Expr(for_each),
                ],
                1,
                None,
            );

        assert!(output.contains("Object.keys(source)"), "{output}");
        assert!(output.contains("keys.forEach(visit)"), "{output}");
        assert!(!output.contains("export *"), "{output}");
    }

    #[test]
    fn test_stmt_codegen_only_skips_structural_module_exports_boilerplate() {
        let assignment = |object| Statement::Assign {
            target: crate::ir::AssignTarget::Member {
                object,
                property: "__esModule".into(),
            },
            value: Expression::constant(Constant::Bool(true)),
        };
        let member = |name: &str| {
            Expression::member(Expression::Value(Value::Variable(name.into())), "exports")
        };

        let mut codegen = Codegen::new(CodegenOptions::new());
        let arbitrary = codegen.generate_stmt(&assignment(member("container")));
        assert!(
            arbitrary.contains("container.exports.__esModule = true;"),
            "{arbitrary}"
        );

        let actual = codegen.generate_stmt(&assignment(member("module")));
        assert!(actual.is_empty(), "{actual}");
    }

    #[test]
    fn test_esm_preserves_unproven_require_wrappers_and_computed_members() {
        let require = || {
            Expression::call(
                Expression::Value(Value::Variable("require".into())),
                vec![Expression::constant(Constant::Integer(0))],
            )
        };
        let wrapped = Expression::call(
            Expression::Value(Value::Variable("transform".into())),
            vec![require()],
        );
        let computed = Expression::index(
            require(),
            Expression::Value(Value::Variable("runtimeKey".into())),
        );
        let output = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::from([(0, "dependency".to_string())]))
            .generate_esm_module(
                &[
                    Statement::let_stmt("wrapped", wrapped),
                    Statement::let_stmt("computed", computed),
                ],
                1,
                None,
            );

        assert!(
            output.contains("transform(require(\"dependency\"))"),
            "{output}"
        );
        assert!(
            output.contains("require(\"dependency\")[runtimeKey]"),
            "{output}"
        );
        assert!(!output.contains("import wrapped"), "{output}");
        assert!(!output.contains("import computed"), "{output}");
    }

    #[test]
    fn test_esm_only_skips_structural_esmodule_marker() {
        let descriptor = Expression::Object {
            properties: vec![ObjectProperty {
                key: PropertyKey::Ident("value".into()),
                value: Expression::constant(Constant::Bool(true)),
            }],
        };
        let define_marker = |target| {
            Expression::call(
                Expression::member(
                    Expression::Value(Value::Variable("Object".into())),
                    "defineProperty",
                ),
                vec![
                    target,
                    Expression::constant(Constant::String("__esModule".into())),
                    descriptor.clone(),
                ],
            )
        };
        let arbitrary = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[
                    Statement::let_stmt(
                        "observed",
                        Expression::member(
                            Expression::Value(Value::Variable("custom".into())),
                            "__esModule",
                        ),
                    ),
                    Statement::Expr(define_marker(Expression::Value(Value::Variable(
                        "custom".into(),
                    )))),
                ],
                1,
                None,
            );
        assert!(arbitrary.contains("custom.__esModule"), "{arbitrary}");
        assert!(arbitrary.contains("defineProperty(custom"), "{arbitrary}");

        let marker = Codegen::new(CodegenOptions::new())
            .with_esm_mode(BTreeMap::new())
            .generate_esm_module(
                &[Statement::Expr(define_marker(Expression::Value(
                    Value::Variable("exports".into()),
                )))],
                1,
                None,
            );
        assert!(!marker.contains("defineProperty"), "{marker}");
    }

    #[test]
    fn test_codegen_preserves_name_based_cleanup_candidates() {
        let mut codegen = Codegen::new(CodegenOptions::new());
        let alias = codegen.generate_stmt(&Statement::let_stmt(
            "Object2",
            Expression::member(Expression::Value(Value::Global), "Object"),
        ));
        assert!(alias.contains("Object2 = globalThis.Object"), "{alias}");

        let interop = codegen.generate_expr(&Expression::member(
            Expression::call(
                Expression::Value(Value::Variable("myinterop".into())),
                vec![Expression::Value(Value::Variable("value".into()))],
            ),
            "default",
        ));
        assert_eq!(interop, "myinterop(value).default");

        let apply = codegen.generate_expr(&Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("callable".into())),
                "apply",
            ),
            vec![
                Expression::Value(Value::Variable("receiver".into())),
                Expression::Value(Value::Variable("arguments".into())),
            ],
        ));
        assert_eq!(apply, "callable.apply(receiver, arguments)");

        let builtin = codegen.generate_expr(&Expression::call(
            Expression::member(
                Expression::Value(Value::Variable("HermesBuiltin_copyDataProperties".into())),
                "call",
            ),
            vec![
                Expression::Value(Value::Variable("receiver".into())),
                Expression::Value(Value::Variable("target".into())),
                Expression::Value(Value::Variable("source".into())),
                Expression::Value(Value::Variable("excluded".into())),
            ],
        ));
        assert_eq!(
            builtin,
            "HermesBuiltin_copyDataProperties.call(receiver, target, source, excluded)"
        );
    }
}
