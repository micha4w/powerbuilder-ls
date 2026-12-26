use std::ptr;

use tower_lsp::{jsonrpc, lsp_types};

use crate::{
    builder,
    resolver::{ResolvedLValue, ResolvedType},
    solution,
    types::*,
};

use super::{ls::PowerBuilderLS, ls_context::LSContext};

impl PowerBuilderLS {
    pub(super) fn goto_definition_capabilities(&self, caps: &mut lsp_types::ServerCapabilities) {
        caps.definition_provider = Some(lsp_types::OneOf::Left(true));
    }

    pub(super) fn goto_definition_impl(
        &self,
        ctx: &LSContext<'_>,
    ) -> jsonrpc::Result<Option<Range>> {
        let Some(lowest_node) = ctx.nodes.last() else {
            return Ok(None);
        };

        let mut range = None;
        match &lowest_node {
            builder::Node::VariableDeclaration(var) => {
                range = Some(var.access.name.range.clone());
            }
            builder::Node::InstanceVariableDeclaration(var) => {
                range = Some(var.variable.access.name.range.clone());
            }
            builder::Node::ScopedVariableDeclaration(var) => {
                range = Some(var.variable.access.name.range.clone());
            }
            builder::Node::Label(token) => {
                if let Some(body) = &ctx.body {
                    if let Some(label) = body.labels.get(&(&token.content).into()) {
                        range = Some(label.range.clone());
                    }
                }
            }
            builder::Node::FunctionDeclaration(func) => {
                if let Some(solution::ClassRef { class, .. }) = &ctx.class {
                    if let Some(funcs) = class.functions.get(&(&func.name.content).into()) {
                        for (_, def_decl) in funcs {
                            if let (Some(def), Some(decl)) =
                                (&def_decl.declaration, &def_decl.definition)
                            {
                                if ptr::eq(decl.header.parsed, *func) {
                                    range = Some(def.header.parsed.name.range.clone());
                                    break;
                                }
                                if ptr::eq(def.header.parsed, *func) {
                                    range = Some(decl.header.parsed.name.range.clone());
                                    break;
                                }
                            }
                        }
                    }
                }
            }
            builder::Node::EventDeclaration(event) => {
                if let Some(solution::ClassRef { class, .. }) = &ctx.class {
                    if let Some(def_decl) = class.events.get(&(&event.name.content).into()) {
                        if let (Some(def), Some(decl)) =
                            (&def_decl.declaration, &def_decl.definition)
                        {
                            if ptr::eq(decl.header.parsed, *event) {
                                range = Some(def.header.parsed.name.range.clone());
                            } else if ptr::eq(def.header.parsed, *event) {
                                range = Some(decl.header.parsed.name.range.clone());
                            }
                        }
                    }
                }
            }
            builder::Node::LValue(lvalue) => {
                if let Found::Yes(resolved) = ctx.annotations.lvalue(lvalue) {
                    match resolved {
                        ResolvedLValue::Variable(_, var) => {
                            range = Some(var.parsed().access.name.range.clone());
                        }
                        ResolvedLValue::Function(_, func) => {
                            range = Some(func.header().parsed.name.range.clone());
                        }
                        ResolvedLValue::Member(_, var) => {
                            range = Some(var.parsed().access.name.range.clone());
                        }
                        ResolvedLValue::Method(_, callable) => match callable {
                            OneOf::Left(func) => {
                                range = Some(func.header().parsed.name.range.clone());
                            }
                            OneOf::Right(event) => {
                                range = Some(event.header().parsed.name.range.clone());
                            }
                        },
                    }
                }
            }
            builder::Node::Expression(_expr) => {}
            builder::Node::Statement(_) => {}
            builder::Node::DataType(dt) => {
                if let Some(resolved) = ctx.annotations.datatype(&dt.range) {
                    if let ResolvedType::Class(fc) = resolved.unnested() {
                        range = Some(fc.class.parsed.class.name.range.clone());
                    };
                };
            }
        }

        Ok(range)
    }
}
