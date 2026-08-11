use super::{Codegen, DescriptorInfo, EsmClassification};
use crate::ir::{AssignTarget, Constant, Expression, PropertyKey, Statement, Value, Visitor};

struct LiveBindingProof {
    binding_seen: bool,
    paired_writes: usize,
    valid: bool,
}

struct NestedLiveBindingWriteFinder<'a> {
    codegen: &'a Codegen,
    keys: std::collections::HashSet<String>,
    all: bool,
}

struct ExportsAliasInvalidationFinder<'a> {
    codegen: &'a Codegen,
    found: bool,
}

impl<'ir> Visitor<'ir> for ExportsAliasInvalidationFinder<'_> {
    fn visit_statement(&mut self, statement: &'ir Statement) {
        if self.codegen.statement_invalidates_exports_alias(statement) {
            self.found = true;
            return;
        }
        self.walk_statement(statement);
    }

    fn visit_expression(&mut self, expression: &'ir Expression) {
        if matches!(
            expression,
            Expression::Assignment { target, value }
                if self.codegen.expression_assignment_invalidates_exports_alias(target, value)
        ) {
            self.found = true;
            return;
        }
        self.walk_expression(expression);
    }
}

impl<'ir> Visitor<'ir> for NestedLiveBindingWriteFinder<'_> {
    fn visit_statement(&mut self, statement: &'ir Statement) {
        if !self.all {
            self.walk_statement(statement);
        }
    }

    fn visit_expression(&mut self, expression: &'ir Expression) {
        if self.all {
            return;
        }
        if let Expression::Assignment { target, .. } = expression {
            self.record(self.codegen.expression_live_binding_write(target));
        }
        self.record(self.codegen.define_property_live_binding_write(expression));
        if self.all {
            return;
        }
        self.walk_expression(expression);
    }
}

impl NestedLiveBindingWriteFinder<'_> {
    fn record(&mut self, target: Option<LiveBindingWrite>) {
        match target {
            Some(LiveBindingWrite::Key(key)) => {
                self.keys.insert(key);
            }
            Some(LiveBindingWrite::All) => self.all = true,
            None => {}
        }
    }
}

enum LiveBindingWrite {
    Key(String),
    All,
}

impl Codegen {
    // Generate ESM-style module output from IR statements.
    // Classifies statements into body and exports at the IR level,
    // replacing regex-based text rewriting.
    pub fn generate_esm_module(
        &mut self,
        statements: &[Statement],
        module_id: u32,
        module_name: Option<&str>,
    ) -> String {
        use std::collections::{HashMap, HashSet};

        let mut descriptor_uses = HashMap::<&str, (usize, bool)>::new();
        for stmt in statements {
            let definition = match stmt {
                Statement::Let { name, value, .. }
                | Statement::Assign {
                    target: crate::ir::AssignTarget::Variable(name),
                    value,
                } => Some((name, value)),
                _ => None,
            };
            if let Some((name, value)) = definition {
                if self.extract_descriptor_info(value).is_some() {
                    descriptor_uses.entry(name.as_str()).or_default();
                }
            }
        }
        let previous_object_shadowed = self.object_builtin_shadowed;
        self.object_builtin_shadowed = Self::top_level_shadows_object(statements);
        let mut descriptor_vars = HashMap::<String, DescriptorInfo>::new();
        let local_bindings = Self::top_level_binding_names(statements, &mut descriptor_uses);
        let exports_alias_invalidated = self.exports_alias_invalidated(statements);
        let redundant_undefined = self.redundant_undefined_initializers(statements);
        let duplicate_exports =
            self.duplicate_export_keys(statements, &redundant_undefined, exports_alias_invalidated);
        let live_binding_exports = if exports_alias_invalidated {
            HashSet::new()
        } else {
            self.proven_live_binding_exports(statements)
        };
        let mut output = String::new();
        if let Some(name) = module_name {
            output.push_str(&format!("// Module {module_id} ({name})\n"));
        } else {
            output.push_str(&format!("// Module {module_id}\n"));
        }
        let content_start = output.len();

        for (index, stmt) in statements.iter().enumerate() {
            let descriptor_definition = match stmt {
                Statement::Let { name, value, .. }
                | Statement::Assign {
                    target: crate::ir::AssignTarget::Variable(name),
                    value,
                } => Some((name, value)),
                _ => None,
            };
            if let Some((name, value)) = descriptor_definition {
                if descriptor_uses.get(name.as_str()) == Some(&(1, false)) {
                    if let Some(info) = self.extract_descriptor_info(value) {
                        descriptor_vars.insert(name.clone(), info);
                    }
                }
            }

            if exports_alias_invalidated && self.writes_exports_object(stmt) {
                output.push_str("// Unresolved write through detached exports alias\n");
                output.push_str(&self.generate_stmt(stmt));
                continue;
            }

            if self
                .static_export_key(stmt)
                .is_some_and(|key| live_binding_exports.contains(&key))
            {
                output.push_str(&self.generate_stmt(stmt));
                continue;
            }

            if redundant_undefined.contains(&index) {
                continue;
            }

            if let Some(key) = self.static_export_key(stmt) {
                if duplicate_exports.contains(&key) {
                    output.push_str(&format!("// Unresolved duplicate export: {key}\n"));
                    output.push_str(&self.generate_stmt(stmt));
                    continue;
                }
                if key != "default" {
                    let existing_binding = Self::exports_existing_binding(stmt, &key);
                    if existing_binding && !local_bindings.contains(&key) {
                        output
                            .push_str(&format!("// Unresolved unbound export reference: {key}\n"));
                        output.push_str(&self.generate_stmt(stmt));
                        continue;
                    }
                    if local_bindings.contains(&key) && !existing_binding {
                        output
                            .push_str(&format!("// Unresolved export binding collision: {key}\n"));
                        output.push_str(&self.generate_stmt(stmt));
                        continue;
                    }
                }
            }

            match self.classify_esm_stmt_with_descriptors(stmt, &descriptor_vars, &local_bindings) {
                EsmClassification::Export(line) => {
                    output.push_str(&line);
                    output.push('\n');
                }
                EsmClassification::Skip => {}
                EsmClassification::Body => output.push_str(&self.generate_stmt(stmt)),
            }
            if let Statement::Let { name, .. } = stmt {
                let name = crate::util::sanitize_identifier(name);
                if live_binding_exports.contains(&name) {
                    output.push_str(&format!("export {{ {name} }};\n"));
                }
            }
        }

        let trimmed_len = output[content_start..].trim_end().len();
        output.truncate(content_start + trimmed_len);
        if output.len() > content_start {
            output.push('\n');
        }

        self.object_builtin_shadowed = previous_object_shadowed;
        output
    }

    fn duplicate_export_keys(
        &self,
        statements: &[Statement],
        ignored: &std::collections::HashSet<usize>,
        exports_alias_invalidated: bool,
    ) -> std::collections::HashSet<String> {
        let mut counts = std::collections::HashMap::<String, usize>::new();
        for (index, statement) in statements.iter().enumerate() {
            if ignored.contains(&index) {
                continue;
            }
            if exports_alias_invalidated && self.writes_exports_object(statement) {
                continue;
            }
            if let Some(key) = self.static_export_key(statement) {
                *counts.entry(key).or_default() += 1;
            }
        }
        counts
            .into_iter()
            .filter_map(|(key, count)| (count > 1).then_some(key))
            .collect()
    }

    fn redundant_undefined_initializers(
        &self,
        statements: &[Statement],
    ) -> std::collections::HashSet<usize> {
        let mut later_values = std::collections::HashSet::<String>::new();
        let mut redundant = std::collections::HashSet::new();
        for (index, statement) in statements.iter().enumerate().rev() {
            let Some(key) = self.static_export_key(statement) else {
                continue;
            };
            if self.undefined_property_export_key(statement).as_deref() == Some(key.as_str()) {
                if later_values.contains(&key) {
                    redundant.insert(index);
                }
            } else {
                later_values.insert(key);
            }
        }
        redundant
    }

    fn undefined_property_export_key(&self, statement: &Statement) -> Option<String> {
        use crate::ir::{AssignTarget, Statement};

        let Statement::Assign {
            target: AssignTarget::Member { object, property },
            value,
        } = statement
        else {
            return None;
        };
        (property != "__esModule"
            && self.is_export_container_expr(object)
            && crate::ir::is_undefined_expr(value))
        .then(|| property.clone())
    }

    fn writes_exports_object(&self, statement: &Statement) -> bool {
        use crate::ir::AssignTarget;

        match statement {
            Statement::Assign {
                target: AssignTarget::Member { object, .. } | AssignTarget::Index { object, .. },
                ..
            } => self.is_exports_expr(object),
            Statement::Expr(expression) => self
                .define_property_parts(expression)
                .is_some_and(|(target, _, _)| self.is_exports_expr(target)),
            _ => false,
        }
    }

    fn top_level_binding_names<'a>(
        statements: &'a [Statement],
        descriptor_uses: &mut std::collections::HashMap<&'a str, (usize, bool)>,
    ) -> std::collections::HashSet<String> {
        use crate::ir::Expression;

        let mut bindings = std::collections::HashSet::new();
        for statement in statements {
            match statement {
                Statement::Let { name, .. }
                | Statement::Assign {
                    target: crate::ir::AssignTarget::Variable(name),
                    ..
                } => {
                    if let Some((writes, _)) = descriptor_uses.get_mut(name.as_str()) {
                        *writes += 1;
                    }
                }
                Statement::Assign {
                    target: crate::ir::AssignTarget::Member { object, .. },
                    ..
                } => {
                    if let Expression::Value(crate::ir::Value::Variable(name)) = object {
                        if let Some((_, mutated)) = descriptor_uses.get_mut(name.as_str()) {
                            *mutated = true;
                        }
                    }
                }
                _ => {}
            }
            if let Some(name) = match statement {
                Statement::Let { name, .. } | Statement::Class { name, .. } => {
                    Some(crate::util::sanitize_identifier(name))
                }
                Statement::Expr(Expression::Function {
                    name: Some(name), ..
                }) => Some(crate::util::sanitize_identifier(name)),
                _ => None,
            } {
                bindings.insert(name);
            }
        }
        bindings
    }

    fn exports_alias_invalidated(&self, statements: &[Statement]) -> bool {
        let mut finder = ExportsAliasInvalidationFinder {
            codegen: self,
            found: false,
        };
        for statement in statements {
            finder.visit_statement(statement);
            if finder.found {
                return true;
            }
        }
        false
    }

    fn statement_invalidates_exports_alias(&self, statement: &Statement) -> bool {
        match statement {
            Statement::Let { name, .. } | Statement::Class { name, .. } => {
                self.factory_roles.is_exports_param(name)
            }
            Statement::Assign { target, value } => {
                let safe_alias = self.is_exports_expr(value) || self.is_module_exports_expr(value);
                matches!(
                    target,
                    AssignTarget::Member { object, property }
                        if property == "exports" && self.is_module_expr(object) && !safe_alias
                ) || (Self::assign_target_rebinds_exports(target, &self.factory_roles)
                    && !safe_alias)
            }
            Statement::ForOf { variable, .. } | Statement::ForIn { variable, .. } => {
                self.factory_roles.is_exports_param(variable)
            }
            Statement::TryCatch {
                catch_param: Some(name),
                ..
            } => self.factory_roles.is_exports_param(name),
            _ => false,
        }
    }

    fn expression_assignment_invalidates_exports_alias(
        &self,
        target: &Expression,
        value: &Expression,
    ) -> bool {
        let safe_alias = self.is_exports_expr(value) || self.is_module_exports_expr(value);
        if safe_alias {
            return false;
        }
        matches!(
            target,
            Expression::Value(Value::Variable(name))
                if self.factory_roles.is_exports_param(name)
        ) || matches!(
            target,
            Expression::Member {
                object,
                property: PropertyKey::Ident(property) | PropertyKey::String(property),
                ..
            } if property == "exports" && self.is_module_expr(object)
        )
    }

    fn assign_target_rebinds_exports(
        target: &AssignTarget,
        roles: &crate::analysis::metro::FactoryRoles,
    ) -> bool {
        match target {
            AssignTarget::Variable(name) => roles.is_exports_param(name),
            AssignTarget::DestructuringArray(elements) => elements
                .iter()
                .flatten()
                .any(|(target, _)| Self::assign_target_rebinds_exports(target, roles)),
            AssignTarget::DestructuringArrayRest { elements, rest } => {
                elements
                    .iter()
                    .flatten()
                    .any(|(target, _)| Self::assign_target_rebinds_exports(target, roles))
                    || Self::assign_target_rebinds_exports(rest, roles)
            }
            AssignTarget::DestructuringObject(properties) => properties
                .iter()
                .any(|(_, target, _)| Self::assign_target_rebinds_exports(target, roles)),
            AssignTarget::DestructuringObjectRest { properties, rest } => {
                properties
                    .iter()
                    .any(|(_, target, _)| Self::assign_target_rebinds_exports(target, roles))
                    || Self::assign_target_rebinds_exports(rest, roles)
            }
            AssignTarget::Rest(target) => Self::assign_target_rebinds_exports(target, roles),
            _ => false,
        }
    }

    fn top_level_shadows_object(statements: &[Statement]) -> bool {
        struct ObjectShadowFinder(bool);

        impl<'a> crate::ir::Visitor<'a> for ObjectShadowFinder {
            fn visit_statement(&mut self, statement: &'a Statement) {
                let name = match statement {
                    Statement::Let { name, .. }
                    | Statement::Class { name, .. }
                    | Statement::Assign {
                        target: crate::ir::AssignTarget::Variable(name),
                        ..
                    } => Some(name),
                    _ => None,
                };
                if name.is_some_and(|name| crate::util::sanitize_identifier(name) == "Object") {
                    self.0 = true;
                    return;
                }
                self.walk_statement(statement);
            }

            fn visit_expression(&mut self, expression: &'a crate::ir::Expression) {
                if matches!(
                    expression,
                    crate::ir::Expression::Function { name: Some(name), .. }
                        if crate::util::sanitize_identifier(name) == "Object"
                ) {
                    self.0 = true;
                    return;
                }
                self.walk_expression(expression);
            }
        }

        let mut finder = ObjectShadowFinder(false);
        for statement in statements {
            crate::ir::Visitor::visit_statement(&mut finder, statement);
            if finder.0 {
                return true;
            }
        }
        false
    }

    fn exports_existing_binding(statement: &Statement, key: &str) -> bool {
        use crate::ir::{Expression, Value};

        matches!(
            statement,
            Statement::Assign {
                value: Expression::Value(Value::Variable(name)),
                ..
            } if crate::util::sanitize_identifier(name) == key
        )
    }

    fn static_export_key(&self, statement: &Statement) -> Option<String> {
        use crate::ir::AssignTarget;

        if let Statement::Assign { target, value } = statement {
            let AssignTarget::Member { object, property } = target else {
                return None;
            };
            if (self.is_module_expr(object)
                && property == "exports"
                && self.is_module_exports_expr(value))
                || (self.is_module_exports_expr(object)
                    && property == "default"
                    && self.is_module_exports_expr(value))
            {
                return None;
            }
            if self.is_export_container_expr(object) {
                return match property.as_str() {
                    "__esModule" => None,
                    "default" => Some("default".to_string()),
                    _ => Some(property.clone()),
                };
            }
            return (self.is_module_expr(object) && property == "exports")
                .then(|| "default".to_string());
        }

        let Statement::Expr(expression) = statement else {
            return None;
        };
        let (property, _) = self.define_property_export_parts(expression)?;
        match property {
            "__esModule" => None,
            "default" => Some("default".to_string()),
            _ => Some(property.to_string()),
        }
    }

    fn proven_live_binding_exports(
        &self,
        statements: &[Statement],
    ) -> std::collections::HashSet<String> {
        let mut proofs = std::collections::HashMap::<String, LiveBindingProof>::new();
        for statement in statements {
            let Statement::Let { name, value, kind } = statement else {
                continue;
            };
            let name = crate::util::sanitize_identifier(name);
            if !matches!(kind, crate::ir::VarKind::Const)
                && super::is_valid_binding_identifier(&name)
                && self.export_member_name(value) == Some(name.as_str())
            {
                proofs.entry(name).or_insert(LiveBindingProof {
                    binding_seen: false,
                    paired_writes: 0,
                    valid: true,
                });
            }
        }
        if proofs.is_empty() {
            return std::collections::HashSet::new();
        }

        let mut expression_writes = NestedLiveBindingWriteFinder {
            codegen: self,
            keys: std::collections::HashSet::new(),
            all: false,
        };
        for statement in statements {
            expression_writes.visit_statement(statement);
            if expression_writes.all {
                return std::collections::HashSet::new();
            }
        }
        for key in expression_writes.keys {
            if let Some(proof) = proofs.get_mut(&key) {
                proof.valid = false;
            }
        }

        let mut all_invalid = false;
        self.scan_live_binding_statements(statements, true, &mut proofs, &mut all_invalid);
        if all_invalid {
            return std::collections::HashSet::new();
        }
        proofs
            .into_iter()
            .filter_map(|(name, proof)| {
                (proof.valid && proof.binding_seen && proof.paired_writes > 0).then_some(name)
            })
            .collect()
    }

    fn scan_live_binding_statements(
        &self,
        statements: &[Statement],
        top_level: bool,
        proofs: &mut std::collections::HashMap<String, LiveBindingProof>,
        all_invalid: &mut bool,
    ) {
        for (index, statement) in statements.iter().enumerate() {
            if *all_invalid {
                return;
            }
            match statement {
                Statement::Let { name, value, .. } => {
                    let key = crate::util::sanitize_identifier(name);
                    if let Some(proof) = proofs.get_mut(&key) {
                        if top_level
                            && !proof.binding_seen
                            && self.export_member_name(value) == Some(key.as_str())
                        {
                            proof.binding_seen = true;
                        } else {
                            proof.valid = false;
                        }
                    }
                }
                Statement::Assign { target, value } => {
                    if self.replaces_module_exports(target) {
                        *all_invalid = true;
                    } else if let Some(property) = self.export_write_property(target) {
                        match property {
                            Some(key) => {
                                if let Some(proof) = proofs.get_mut(key) {
                                    if top_level
                                        && !proof.binding_seen
                                        && crate::ir::is_undefined_expr(value)
                                    {
                                        continue;
                                    }
                                    let paired = statements.get(index + 1).is_some_and(|next| {
                                        matches!(
                                            next,
                                            Statement::Assign {
                                                target: AssignTarget::Variable(name),
                                                value: local_value,
                                            } if crate::util::sanitize_identifier(name) == key
                                                && local_value == value
                                                && matches!(value, Expression::Value(_))
                                        )
                                    });
                                    if paired {
                                        proof.paired_writes += 1;
                                    } else {
                                        proof.valid = false;
                                    }
                                }
                            }
                            None => *all_invalid = true,
                        }
                    } else {
                        let paired_key = self.paired_live_binding_tail(statements, index);
                        Self::invalidate_assign_target_writes(
                            target,
                            paired_key.as_deref(),
                            proofs,
                        );
                    }
                }
                Statement::Delete { target, .. } => match self.export_expression_property(target) {
                    Some(Some(key)) => {
                        if let Some(proof) = proofs.get_mut(key) {
                            proof.valid = false;
                        }
                    }
                    Some(None) => *all_invalid = true,
                    None => {}
                },
                Statement::ForOf { variable, body, .. }
                | Statement::ForIn { variable, body, .. } => {
                    let key = crate::util::sanitize_identifier(variable);
                    if let Some(proof) = proofs.get_mut(&key) {
                        proof.valid = false;
                    }
                    self.scan_live_binding_statements(body, false, proofs, all_invalid);
                }
                Statement::If {
                    then_body,
                    else_body,
                    ..
                } => {
                    self.scan_live_binding_statements(then_body, false, proofs, all_invalid);
                    self.scan_live_binding_statements(else_body, false, proofs, all_invalid);
                }
                Statement::While { body, .. }
                | Statement::DoWhile { body, .. }
                | Statement::Block(body) => {
                    self.scan_live_binding_statements(body, false, proofs, all_invalid);
                }
                Statement::For {
                    init, update, body, ..
                } => {
                    if let Some(init) = init {
                        self.scan_live_binding_statements(
                            std::slice::from_ref(init.as_ref()),
                            false,
                            proofs,
                            all_invalid,
                        );
                    }
                    self.scan_live_binding_statements(body, false, proofs, all_invalid);
                    if let Some(update) = update {
                        self.scan_live_binding_statements(
                            std::slice::from_ref(update.as_ref()),
                            false,
                            proofs,
                            all_invalid,
                        );
                    }
                }
                Statement::Switch { cases, default, .. } => {
                    for (_, body) in cases {
                        self.scan_live_binding_statements(body, false, proofs, all_invalid);
                    }
                    if let Some(body) = default {
                        self.scan_live_binding_statements(body, false, proofs, all_invalid);
                    }
                }
                Statement::TryCatch {
                    try_body,
                    catch_param,
                    catch_body,
                    finally_body,
                } => {
                    if let Some(key) = catch_param
                        .as_ref()
                        .map(|name| crate::util::sanitize_identifier(name))
                    {
                        if let Some(proof) = proofs.get_mut(&key) {
                            proof.valid = false;
                        }
                    }
                    self.scan_live_binding_statements(try_body, false, proofs, all_invalid);
                    self.scan_live_binding_statements(catch_body, false, proofs, all_invalid);
                    self.scan_live_binding_statements(finally_body, false, proofs, all_invalid);
                }
                _ => {}
            }
        }
    }

    fn export_member_name<'a>(&self, expression: &'a Expression) -> Option<&'a str> {
        match expression {
            Expression::Member {
                object,
                property: PropertyKey::Ident(property) | PropertyKey::String(property),
                ..
            } if self.is_export_container_expr(object) => Some(property),
            _ => None,
        }
    }

    fn paired_live_binding_tail(&self, statements: &[Statement], index: usize) -> Option<String> {
        let Statement::Assign {
            target: AssignTarget::Variable(name),
            value,
        } = statements.get(index)?
        else {
            return None;
        };
        let Statement::Assign {
            target: export_target,
            value: export_value,
        } = statements.get(index.checked_sub(1)?)?
        else {
            return None;
        };
        let Some(Some(property)) = self.export_write_property(export_target) else {
            return None;
        };
        let key = crate::util::sanitize_identifier(name);
        (property == key && export_value == value && matches!(export_value, Expression::Value(_)))
            .then_some(key)
    }

    fn expression_live_binding_write(&self, target: &Expression) -> Option<LiveBindingWrite> {
        match target {
            Expression::Value(Value::Variable(name)) => Some(LiveBindingWrite::Key(
                crate::util::sanitize_identifier(name),
            )),
            Expression::Member {
                object,
                property: PropertyKey::Ident(property) | PropertyKey::String(property),
                ..
            } if self.is_export_container_expr(object) => {
                Some(LiveBindingWrite::Key(property.clone()))
            }
            Expression::Member { object, .. } if self.is_export_container_expr(object) => {
                Some(LiveBindingWrite::All)
            }
            Expression::Member {
                object,
                property: PropertyKey::Ident(property) | PropertyKey::String(property),
                ..
            } if self.is_module_expr(object) && property == "exports" => {
                Some(LiveBindingWrite::All)
            }
            _ => None,
        }
    }

    fn define_property_live_binding_write(
        &self,
        expression: &Expression,
    ) -> Option<LiveBindingWrite> {
        let Expression::Call { callee, arguments } = expression else {
            return None;
        };
        if !matches!(
            callee.as_ref(),
            Expression::Member {
                property: PropertyKey::Ident(name) | PropertyKey::String(name),
                ..
            } if name == "defineProperty"
        ) {
            return None;
        }
        let arguments = Self::effective_args(arguments);
        let name = match arguments {
            [target, name, _, ..] if self.is_export_container_expr(target) => name,
            [_, target, name, _, ..] if self.is_export_container_expr(target) => name,
            _ => return None,
        };
        match name {
            Expression::Value(Value::Constant(Constant::String(name))) => {
                Some(LiveBindingWrite::Key(name.clone()))
            }
            _ => Some(LiveBindingWrite::All),
        }
    }

    fn export_expression_property<'a>(
        &self,
        expression: &'a Expression,
    ) -> Option<Option<&'a str>> {
        match expression {
            Expression::Member {
                object,
                property: PropertyKey::Ident(property) | PropertyKey::String(property),
                ..
            } if self.is_export_container_expr(object) => Some(Some(property)),
            Expression::Member { object, .. } if self.is_export_container_expr(object) => {
                Some(None)
            }
            _ => None,
        }
    }

    fn export_write_property<'a>(&self, target: &'a AssignTarget) -> Option<Option<&'a str>> {
        match target {
            AssignTarget::Member { object, property } if self.is_export_container_expr(object) => {
                Some(Some(property))
            }
            AssignTarget::Index { object, .. } if self.is_export_container_expr(object) => {
                Some(None)
            }
            _ => None,
        }
    }

    fn replaces_module_exports(&self, target: &AssignTarget) -> bool {
        matches!(
            target,
            AssignTarget::Member { object, property }
                if property == "exports" && self.is_module_expr(object)
        )
    }

    fn invalidate_assign_target_writes(
        target: &AssignTarget,
        skip: Option<&str>,
        proofs: &mut std::collections::HashMap<String, LiveBindingProof>,
    ) {
        match target {
            AssignTarget::Variable(name) => {
                let key = crate::util::sanitize_identifier(name);
                if skip != Some(key.as_str()) {
                    if let Some(proof) = proofs.get_mut(&key) {
                        proof.valid = false;
                    }
                }
            }
            AssignTarget::DestructuringArray(elements) => {
                for (target, _) in elements.iter().flatten() {
                    Self::invalidate_assign_target_writes(target, skip, proofs);
                }
            }
            AssignTarget::DestructuringArrayRest { elements, rest } => {
                for (target, _) in elements.iter().flatten() {
                    Self::invalidate_assign_target_writes(target, skip, proofs);
                }
                Self::invalidate_assign_target_writes(rest, skip, proofs);
            }
            AssignTarget::DestructuringObject(properties) => {
                for (_, target, _) in properties {
                    Self::invalidate_assign_target_writes(target, skip, proofs);
                }
            }
            AssignTarget::DestructuringObjectRest { properties, rest } => {
                for (_, target, _) in properties {
                    Self::invalidate_assign_target_writes(target, skip, proofs);
                }
                Self::invalidate_assign_target_writes(rest, skip, proofs);
            }
            AssignTarget::Rest(target) => {
                Self::invalidate_assign_target_writes(target, skip, proofs);
            }
            _ => {}
        }
    }
}
