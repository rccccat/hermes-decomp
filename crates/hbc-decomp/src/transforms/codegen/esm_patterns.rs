use super::{is_valid_binding_identifier, Codegen, DescriptorInfo, DescriptorValue};

impl Codegen {
    // Try to detect Object.defineProperty(exports, "name", { get: ... }) export patterns.
    // Returns `Some("export const name = ...;")` if the pattern matches.
    pub(super) fn define_property_parts<'a>(
        &self,
        expr: &'a crate::ir::Expression,
    ) -> Option<(
        &'a crate::ir::Expression,
        &'a str,
        &'a crate::ir::Expression,
    )> {
        use crate::ir::{Constant, Expression, Value};

        let Expression::Call { callee, arguments } = expr else {
            return None;
        };
        if !self.is_define_property_expr(callee) {
            return None;
        }

        let args = Self::effective_args(arguments);
        if let [target, Expression::Value(Value::Constant(Constant::String(name))), descriptor, ..] =
            args
        {
            return Some((target, name, descriptor));
        }
        if let [_, target, Expression::Value(Value::Constant(Constant::String(name))), descriptor, ..] =
            args
        {
            return Some((target, name, descriptor));
        }
        None
    }

    pub(super) fn define_property_export_parts<'a>(
        &self,
        expr: &'a crate::ir::Expression,
    ) -> Option<(&'a str, &'a crate::ir::Expression)> {
        let (target, name, descriptor) = self.define_property_parts(expr)?;
        self.is_export_container_expr(target)
            .then_some((name, descriptor))
    }

    // Try to convert defineProperty(exports, "name", descriptor) to ESM export.
    // Uses descriptor_vars map to resolve variable-held descriptors.
    pub(super) fn try_define_property_export_with_descriptors(
        &self,
        expr: &crate::ir::Expression,
        descriptor_vars: &std::collections::HashMap<String, DescriptorInfo>,
        local_bindings: &std::collections::HashSet<String>,
    ) -> Option<String> {
        let (prop_name, descriptor) = self.define_property_export_parts(expr)?;

        // Skip __esModule
        if prop_name == "__esModule" {
            return None;
        }
        if prop_name != "default" && !is_valid_binding_identifier(prop_name) {
            return None;
        }

        match self.resolve_descriptor_value(descriptor, descriptor_vars)? {
            DescriptorValue::Data(value) if prop_name == "default" => {
                Some(format!("export default {};", self.generate_expr(&value)))
            }
            DescriptorValue::Data(value) => {
                if let crate::ir::Expression::Value(crate::ir::Value::Variable(name)) = &value {
                    let name = crate::util::sanitize_identifier(name);
                    if name == prop_name {
                        return local_bindings
                            .contains(&name)
                            .then(|| format!("export {{ {name} }};"));
                    }
                }
                Some(format!(
                    "export const {prop_name} = {};",
                    self.generate_expr(&value)
                ))
            }
            DescriptorValue::Getter(crate::ir::Expression::Value(crate::ir::Value::Constant(
                value,
            ))) if prop_name == "default" => Some(format!("export default {value};")),
            DescriptorValue::Getter(crate::ir::Expression::Value(crate::ir::Value::Constant(
                value,
            ))) => Some(format!("export const {prop_name} = {value};")),
            DescriptorValue::Getter(crate::ir::Expression::Value(crate::ir::Value::Variable(
                name,
            ))) => {
                let name = crate::util::sanitize_identifier(&name);
                if !local_bindings.contains(&name) {
                    return None;
                }
                if name == prop_name {
                    Some(format!("export {{ {name} }};"))
                } else {
                    Some(format!("export {{ {name} as {prop_name} }};"))
                }
            }
            DescriptorValue::Getter(_) => None,
        }
    }
}
