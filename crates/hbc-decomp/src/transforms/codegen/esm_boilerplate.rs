use super::Codegen;
impl Codegen {
    // Skip the `undefined` this-argument that Hermes prepends to call arguments.
    pub(super) fn effective_args(arguments: &[crate::ir::Expression]) -> &[crate::ir::Expression] {
        if arguments.len() >= 2
            && matches!(
                &arguments[0],
                crate::ir::Expression::Value(crate::ir::Value::Constant(
                    crate::ir::Constant::Undefined
                ))
            )
        {
            return &arguments[1..];
        }
        arguments
    }

    // Try to resolve a require(N) or arg1(dependencyMap[N]) call to a module name.
    pub(super) fn resolve_require_module(&self, expr: &crate::ir::Expression) -> Option<String> {
        use crate::ir::{Constant, Expression, Value};

        let (callee, arguments) = match expr {
            Expression::Call { callee, arguments } => (callee, arguments),
            _ => return None,
        };

        if !self.is_require_expr(callee) {
            return None;
        }

        // Get effective args (skip undefined this-binding)
        let args = Self::effective_args(arguments);
        let id_arg = args.first()?;

        // Case 1: require(INTEGER_CONSTANT) — direct module ID
        if let Expression::Value(Value::Constant(Constant::Integer(id))) = id_arg {
            return self.lookup_module_name(u32::try_from(*id).ok()?, true);
        }

        // Case 2: arg1(dependencyMap[N]) — array index into dependency map
        if let Expression::Member { object, .. } = id_arg {
            if self.is_deps_expr(object) {
                if let Some(idx) = Self::extract_array_index(id_arg) {
                    return self.lookup_module_name(idx, false);
                }
            }
        }

        None
    }

    // Extract the integer index from a member expression like `dependencyMap[0]`.
    // Handles both PropertyKey::Index(i64) and PropertyKey::Computed(Integer(N)).
    pub(super) fn extract_array_index(expr: &crate::ir::Expression) -> Option<u32> {
        use crate::ir::{Constant, Expression, PropertyKey, Value};

        match expr {
            Expression::Member {
                property: PropertyKey::Index(idx),
                ..
            } => u32::try_from(*idx).ok(),
            Expression::Member {
                property: PropertyKey::Computed(key),
                ..
            } => {
                if let Expression::Value(Value::Constant(Constant::Integer(idx))) = key.as_ref() {
                    u32::try_from(*idx).ok()
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    // Look up a module name by ID. If `is_absolute_id` is true, treats id as a module ID.
    // If false, treats it as a dependency array index and looks up via dep_names.
    pub(super) fn lookup_module_name(&self, id: u32, is_absolute_id: bool) -> Option<String> {
        if !is_absolute_id {
            // Index-based lookup via dep_names
            if let Some(ref dep_map) = self.dep_names {
                if let Some(name) = dep_map.get(&id) {
                    return Some(name.clone());
                }
            }
            return None;
        }

        // Absolute module ID lookup uses a separate map from dependency indexes.
        if let Some(ref dep_map) = self.absolute_dep_names {
            if let Some(name) = dep_map.get(&id) {
                return Some(name.clone());
            }
        }

        // Fallback to import_map (module_id based)
        if let Some(ref imp_map) = self.import_map {
            if let Some(name) = imp_map.get(&id) {
                return Some(name.clone());
            }
        }

        // Last resort: generic name
        Some(format!("module_{id}"))
    }

    // Check if an expression is __esModule boilerplate that should be skipped.
    pub(super) fn is_esmodule_boilerplate_expr(&self, expr: &crate::ir::Expression) -> bool {
        let Some((target, name, _)) = self.define_property_parts(expr) else {
            return false;
        };
        name == "__esModule"
            && (self.is_exports_expr(target) || self.is_module_exports_expr(target))
    }
}
