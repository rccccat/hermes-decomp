use super::{Codegen, DescriptorInfo, DescriptorValue, EsmClassification};
use crate::ir::Statement;

impl Codegen {
    // Resolve the exported value from a defineProperty descriptor.
    // Handles both inline descriptors and variable references.
    pub(super) fn resolve_descriptor_value(
        &self,
        descriptor: &crate::ir::Expression,
        descriptor_vars: &std::collections::HashMap<String, DescriptorInfo>,
    ) -> Option<DescriptorValue> {
        use crate::ir::{Expression, Value};

        // Case 1: Descriptor is a variable reference → lookup in descriptor_vars
        match descriptor {
            Expression::Value(Value::Variable(name)) => {
                if let Some(info) = descriptor_vars.get(name) {
                    if let Some(value) = &info.getter_return {
                        return Some(DescriptorValue::Getter(value.clone()));
                    }
                    if info.value_prop.is_some() {
                        return Some(DescriptorValue::Data(Expression::member(
                            Expression::Value(Value::Variable(name.clone())),
                            "value",
                        )));
                    }
                }
            }
            Expression::Value(Value::Register(r)) => {
                let key = format!("r{r}");
                if let Some(info) = descriptor_vars.get(&key) {
                    if let Some(value) = &info.getter_return {
                        return Some(DescriptorValue::Getter(value.clone()));
                    }
                    if info.value_prop.is_some() {
                        return Some(DescriptorValue::Data(Expression::member(
                            Expression::Value(Value::Register(*r)),
                            "value",
                        )));
                    }
                }
            }
            _ => {}
        }

        // Case 2: Descriptor is an inline object
        if let Some(info) = self.extract_descriptor_info(descriptor) {
            if let Some(value) = info.getter_return {
                return Some(DescriptorValue::Getter(value));
            }
            return info.value_prop.map(DescriptorValue::Data);
        }

        None
    }

    // Extract descriptor info from an object expression (looking for get/value properties).
    pub(super) fn extract_descriptor_info(
        &self,
        expr: &crate::ir::Expression,
    ) -> Option<DescriptorInfo> {
        use crate::ir::{Expression, PropertyKey};

        let properties = match expr {
            Expression::Object { properties } => properties,
            _ => return None,
        };

        let mut getter_return = None;
        let mut value_prop = None;

        for prop in properties {
            let key_name = match &prop.key {
                PropertyKey::Ident(k) | PropertyKey::String(k) => k.as_str(),
                // A computed key could overwrite `get` or `value` at runtime.
                _ => return None,
            };

            match key_name {
                "get" => {
                    if let Expression::Function { id, .. } = &prop.value {
                        getter_return = self
                            .inline_returns
                            .get(&id.0)
                            .filter(|value| Self::is_liftable_getter_value(value))
                            .cloned()
                            .map(Expression::Value);
                    }
                }
                "value" => {
                    value_prop = Some(prop.value.clone());
                }
                _ => {} // skip enumerable, configurable, writable, set
            }
        }

        if getter_return.is_some() && value_prop.is_some() {
            return None;
        }
        if getter_return.is_some() || value_prop.is_some() {
            Some(DescriptorInfo {
                getter_return,
                value_prop,
            })
        } else {
            None
        }
    }

    fn is_liftable_getter_value(value: &crate::ir::Value) -> bool {
        use crate::ir::Value;

        matches!(value, Value::Variable(_) | Value::Constant(_))
    }

    // Classify an ESM statement with descriptor context for defineProperty resolution.
    pub(super) fn classify_esm_stmt_with_descriptors(
        &self,
        stmt: &Statement,
        descriptor_vars: &std::collections::HashMap<String, DescriptorInfo>,
        local_bindings: &std::collections::HashSet<String>,
    ) -> EsmClassification {
        // First try the Expr handler with descriptors for defineProperty
        if let Statement::Expr(expr) = stmt {
            if self.is_esmodule_boilerplate_expr(expr) {
                return EsmClassification::Skip;
            }
            if let Some(exp) = self.try_define_property_export_with_descriptors(
                expr,
                descriptor_vars,
                local_bindings,
            ) {
                return EsmClassification::Export(exp);
            }
        }

        // Fall back to standard classification for everything else
        self.classify_esm_stmt(stmt)
    }
}
