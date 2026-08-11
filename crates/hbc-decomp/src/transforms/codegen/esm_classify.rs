use super::{is_valid_binding_identifier, Codegen, EsmClassification};
use crate::ir::Statement;

impl Codegen {
    // Classify a single IR statement for ESM output.
    pub(super) fn classify_esm_stmt(&self, stmt: &Statement) -> EsmClassification {
        use crate::ir::{AssignTarget, Constant, Expression, Value};

        match stmt {
            // Skip: return undefined / return;
            Statement::Return(None) => EsmClassification::Skip,
            Statement::Return(Some(expr)) => {
                if matches!(
                    expr,
                    Expression::Value(Value::Constant(Constant::Undefined))
                ) {
                    EsmClassification::Skip
                } else {
                    EsmClassification::Body
                }
            }

            Statement::Let { .. } => EsmClassification::Body,

            // Assign: target = value
            Statement::Assign { target, value } => {
                // Default export: module.exports = value.
                if let AssignTarget::Member { object, property } = target {
                    if self.is_module_expr(object) && property == "exports" {
                        if self.is_module_exports_expr(value) {
                            return EsmClassification::Skip;
                        }
                        return EsmClassification::Export(format!(
                            "export default {};",
                            self.generate_expr(value)
                        ));
                    }

                    // Named/default property export through either `exports` or
                    // the authoritative `module.exports` object.
                    if self.is_export_container_expr(object) {
                        if property == "__esModule" {
                            return EsmClassification::Skip;
                        }
                        // Common self-reference marker, not a distinct value.
                        if self.is_module_exports_expr(object)
                            && property == "default"
                            && self.is_module_exports_expr(value)
                        {
                            return EsmClassification::Skip;
                        }
                        if property == "default" {
                            return EsmClassification::Export(format!(
                                "export default {};",
                                self.generate_expr(value)
                            ));
                        } else if !is_valid_binding_identifier(property) {
                            return EsmClassification::Body;
                        } else {
                            if matches!(
                                value,
                                Expression::Value(Value::Variable(name))
                                    if crate::util::sanitize_identifier(name) == property.as_str()
                            ) {
                                return EsmClassification::Export(format!(
                                    "export {{ {property} }};"
                                ));
                            }
                            return EsmClassification::Export(format!(
                                "export const {property} = {};",
                                self.generate_expr(value)
                            ));
                        }
                    }
                }

                EsmClassification::Body
            }

            // Expr statements: only proven __esModule boilerplate is removed.
            Statement::Expr(expr) => {
                if self.is_esmodule_boilerplate_expr(expr) {
                    EsmClassification::Skip
                } else {
                    EsmClassification::Body
                }
            }

            _ => EsmClassification::Body,
        }
    }
}
