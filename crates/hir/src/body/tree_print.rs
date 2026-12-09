/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Print a representation of the HIR AST for a given entry point into
//! the Body.
//!
//! What is printed is the tree *as a fold with the given `Strategy` sees it*,
//! not the raw arena — making a fold's traversal inspectable is the point of
//! the module. So a node the fold looks through does not appear, and every
//! node is labelled with the id the fold visits it under. Those are two
//! separate claims: under `InvisibleParens` an `Expr::Paren` is both absent
//! *and* replaced by the inner expression under the inner expression's own id,
//! whereas a `*::MacroCall` under `Expand` shows its expansion but keeps the
//! macro call's id, because that is the id the fold reports it against.

use std::fmt;
use std::fmt::Write as _;
use std::str;

use elp_base_db::FileId;

use super::ConditionBody;
use super::DefineBody;
use super::FoldBody;
use super::RecordBody;
use super::SpecBody;
use super::SpecOrCallback;
use crate::AnyAttribute;
use crate::AnyExprId;
use crate::AttributeBody;
use crate::BinarySeg;
use crate::CRClause;
use crate::CallTarget;
use crate::CatchClause;
use crate::Clause;
use crate::ComprehensionBuilder;
use crate::ComprehensionExpr;
use crate::Define;
use crate::Expr;
use crate::ExprId;
use crate::FormIdx;
use crate::FunType;
use crate::FunctionBody;
use crate::FunctionClauseBody;
use crate::FunctionDefId;
use crate::InFile;
use crate::ListType;
use crate::Literal;
use crate::PPCondition;
use crate::PPDirective;
use crate::Pat;
use crate::PatId;
use crate::Record;
use crate::RecordFieldBody;
use crate::RecordFieldId;
use crate::SsrBody;
use crate::Strategy;
use crate::Term;
use crate::TermId;
use crate::TypeAlias;
use crate::TypeExpr;
use crate::TypeExprId;
use crate::db::DefDatabase;
use crate::db::InternDatabase;
use crate::expr::Guards;
use crate::expr::MaybeExpr;
use crate::expr::NamedAtom;
use crate::expr::NativeRecordName;
use crate::fold::MacroStrategy;
use crate::fold::ParenStrategy;
use crate::fold::default_fold_body;
use crate::fold::fold_body;

pub(crate) fn print_expr(body: &FoldBody, expr: ExprId) -> String {
    let mut printer = Printer::new(body);
    printer.print_expr(&expr);
    printer.result()
}

pub(crate) fn print_pat(body: &FoldBody, pat: PatId) -> String {
    let mut printer = Printer::new(body);
    printer.print_pat(&pat);
    printer.result()
}

pub(crate) fn print_type(body: &FoldBody, ty: TypeExprId) -> String {
    let mut printer = Printer::new(body);
    printer.print_type(&ty);
    printer.result()
}

pub(crate) fn print_term(body: &FoldBody, term: TermId) -> String {
    let mut printer = Printer::new(body);
    printer.print_term(&term);
    printer.result()
}

pub(crate) fn print_record(body: &RecordBody, record: &Record) -> String {
    let fold_body = default_fold_body(&body.body);
    let mut printer = Printer::new(&fold_body);

    writeln!(printer, "-record({},", record.name).unwrap();
    printer.indent();
    printer.print_labelled("fields", false, &mut |this| {
        this.print_record_fields(&body.fields);
    });
    printer.dedent();
    write!(printer, ").").ok();

    printer.result()
}

pub(crate) fn print_attribute(body: &AttributeBody, form: &AnyAttribute) -> String {
    let fold_body = default_fold_body(&body.body);
    let mut printer = Printer::new(&fold_body);

    match form {
        AnyAttribute::CompileOption(_) => writeln!(printer, "-compile(").unwrap(),
        AnyAttribute::Attribute(attr) => writeln!(printer, "-{}(", attr.name).unwrap(),
        AnyAttribute::ModuleDocAttribute => writeln!(printer, "-moduledoc(").unwrap(),
        AnyAttribute::ModuleDocMetadataAttribute => writeln!(printer, "-moduledoc(").unwrap(),
        AnyAttribute::DocAttribute => writeln!(printer, "-doc(").unwrap(),
        AnyAttribute::DocMetadataAttribute => writeln!(printer, "-doc(").unwrap(),
    }

    printer.indent();
    printer.print_term(&body.value);
    writeln!(printer).ok();
    printer.dedent();
    write!(printer, ").").ok();

    printer.result()
}

pub(crate) fn print_function(body: &FunctionBody, strategy: Strategy) -> String {
    let mut out = String::new();

    if let Some((_, clause)) = body.clauses().next()
        && let Some(na) = clause.name.clone()
    {
        write!(out, "function: {na}").ok();
    };
    let mut sep = "";
    for (_idx, clause) in body.clauses() {
        write!(out, "{sep}").unwrap();
        sep = ";";
        let fold_body = fold_body(strategy, &clause.body);
        let mut printer = Printer::new_with_strategy(&fold_body, strategy);
        printer.print_clause(&clause.clause);
        write!(out, "{}", printer.result_raw()).unwrap();
    }
    writeln!(out, ".").unwrap();

    out
}

#[allow(dead_code)] // This is used for debugging
pub(crate) fn print_function_clause(clause: &FunctionClauseBody) -> String {
    print_function_clause_with_strategy(
        clause,
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
    )
}
pub(crate) fn print_function_clause_with_strategy(
    clause: &FunctionClauseBody,
    strategy: Strategy,
) -> String {
    let mut out = String::new();

    let fold_body = fold_body(strategy, &clause.body);
    let mut printer = Printer::new_with_strategy(&fold_body, strategy);
    printer.print_clause(&clause.clause);
    write!(out, "{}", printer.result_raw()).unwrap();
    writeln!(out).unwrap();

    out
}

pub(crate) fn print_function_clause_with_strategy_and_range(
    clause: &FunctionClauseBody,
    strategy: Strategy,
    source_map: &crate::BodySourceMap,
) -> String {
    let mut out = String::new();

    let fold_body = fold_body(strategy, &clause.body);
    let mut printer = Printer::new_with_strategy_and_range(&fold_body, strategy, source_map);
    printer.print_clause(&clause.clause);
    write!(out, "{}", printer.result_raw()).unwrap();
    writeln!(out).unwrap();

    out
}

pub(crate) fn print_type_alias(body: &crate::TypeBody, form: &crate::TypeAlias) -> String {
    print_type_alias_with_strategy(
        body,
        form,
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
    )
}

pub(crate) fn print_type_alias_with_strategy(
    body: &crate::TypeBody,
    form: &crate::TypeAlias,
    strategy: Strategy,
) -> String {
    let fold_body = fold_body(strategy, &body.body);
    let mut printer = Printer::new_with_strategy(&fold_body, strategy);

    match form {
        TypeAlias::Regular { .. } => write!(printer, "-type ").unwrap(),
        TypeAlias::Nominal { .. } => write!(printer, "-nominal ").unwrap(),
        TypeAlias::Opaque { .. } => write!(printer, "-opaque ").unwrap(),
    }

    printer.print_args(form.name().name(), &body.vars, |this, &var| {
        write!(this, "{}", var.as_name()).ok();
    });
    write!(printer, " :: ").ok();
    printer.print_type(&body.ty);
    write!(printer, ".").ok();

    printer.result()
}

pub(crate) fn print_spec(body: &SpecBody, form: &SpecOrCallback) -> String {
    let fold_body = default_fold_body(&body.body);
    let mut printer = Printer::new(&fold_body);

    match form {
        SpecOrCallback::Spec(spec) => writeln!(printer, "-spec {}", spec.name.name()).unwrap(),
        SpecOrCallback::Callback(callback) => {
            writeln!(printer, "-callback {}", callback.name.name()).unwrap()
        }
    }
    printer.indent_level += 1;

    let mut sep = "";
    body.sigs.iter().for_each(|sig| {
        write!(printer, "{sep}").unwrap();
        sep = ";\n";

        if sig.args.is_empty() {
            writeln!(printer, "() ->").unwrap();
        } else {
            writeln!(printer, "(").unwrap();
            printer.indent_level += 1;
            let mut args_sep = "";
            for arg in &sig.args {
                write!(printer, "{args_sep}").unwrap();
                args_sep = ",\n";
                printer.print_type(arg);
            }
            printer.indent_level -= 1;
            writeln!(printer, "\n) ->").unwrap();
        }
        printer.indent_level += 1;
        printer.print_type(&sig.result);
        printer.indent_level -= 1;
        if !sig.guards.is_empty() {
            writeln!(printer, "\nwhen").unwrap();
            printer.indent_level += 1;
            sig.guards
                .iter()
                .enumerate()
                .for_each(|(idx, (var, guard))| {
                    if idx > 0 {
                        write!(printer, ", ").unwrap();
                    }
                    writeln!(printer, "{} ::", var.as_name()).unwrap();
                    printer.indent_level += 1;
                    printer.print_type(guard);
                    printer.indent_level -= 1;
                });
        }
    });
    write!(printer, ".").unwrap();
    printer.result()
}

pub(crate) fn print_define(body: &DefineBody, define: &Define) -> String {
    let fold_body = default_fold_body(&body.body);
    let mut printer = Printer::new(&fold_body);
    writeln!(printer, "-define({},", define.name).ok();
    printer.indent();
    printer.print_expr(&body.expr);
    writeln!(printer).ok();
    printer.dedent();
    write!(printer, ").").ok();

    printer.result()
}

pub(crate) fn print_condition(body: &ConditionBody, condition: &PPCondition) -> String {
    let fold_body = default_fold_body(&body.body);
    let mut printer = Printer::new(&fold_body);

    match condition {
        PPCondition::If { .. } => writeln!(printer, "-if(").ok(),
        PPCondition::Elif { .. } => writeln!(printer, "-elif(").ok(),
        _ => return String::new(), // Ifdef/Ifndef/Else/Endif have no expression body
    };

    printer.indent();
    printer.print_expr(&body.expr);
    writeln!(printer).ok();
    printer.dedent();
    write!(printer, ").").ok();

    printer.result()
}

/// Print PP conditions that don't have expression bodies (ifdef, ifndef, else, endif)
pub(crate) fn print_condition_simple(_db: &dyn InternDatabase, condition: &PPCondition) -> String {
    match condition {
        PPCondition::Ifdef { name, .. } => format!("-ifdef({}).\n", name.to_quoted_string()),
        PPCondition::Ifndef { name, .. } => format!("-ifndef({}).\n", name.to_quoted_string()),
        PPCondition::Else { .. } => "-else.\n".to_string(),
        PPCondition::Endif { .. } => "-endif.\n".to_string(),
        // If and Elif are handled by print_condition with body
        PPCondition::If { .. } | PPCondition::Elif { .. } => String::new(),
    }
}

pub(crate) fn print_ssr(body: &SsrBody) -> String {
    let fold_body = default_fold_body(&body.body);
    let mut printer = Printer::new(&fold_body);

    printer.print_herald("SsrBody", &mut |this| {
        this.print_labelled("lhs", true, &mut |this| {
            this.print_labelled("expr", true, &mut |this| {
                this.print_expr(&body.pattern.expr)
            });
            this.print_labelled("pat", false, &mut |this| this.print_pat(&body.pattern.pat));
        });
        this.print_labelled("rhs", true, &mut |this| {
            if let Some(pattern) = &body.template {
                this.print_expr(&pattern.expr);
            }
        });
        this.print_labelled("where", false, &mut |this| {
            if let Some(expr) = &body.where_clause {
                this.print_guards(expr);
            }
        });
    });

    printer.result()
}

#[allow(dead_code)] // This is used for debugging
pub fn print_form_list(db: &dyn DefDatabase, file_id: FileId, strategy: Strategy) -> String {
    let form_list = db.file_form_list(file_id);
    let dbi: &dyn InternDatabase = db;
    form_list
        .forms()
        .iter()
        .flat_map(|&form_idx| -> Option<String> {
            match form_idx {
                FormIdx::FunctionClause(function_id) => {
                    let body =
                        db.function_body(InFile::new(file_id, FunctionDefId::new(function_id)));
                    Some(body.tree_print(strategy))
                }
                FormIdx::TypeAlias(type_alias_id) => {
                    let type_alias = &form_list[type_alias_id];
                    let body = db.type_body(InFile::new(file_id, type_alias_id));
                    Some(body.tree_print(type_alias))
                }
                FormIdx::Spec(spec_id) => {
                    let spec = SpecOrCallback::Spec(form_list[spec_id].clone());
                    let body = db.spec_body(InFile::new(file_id, spec_id));
                    Some(body.tree_print(spec))
                }
                FormIdx::Callback(callback_id) => {
                    let spec = SpecOrCallback::Callback(form_list[callback_id].clone());
                    let body = db.callback_body(InFile::new(file_id, callback_id));
                    Some(body.tree_print(spec))
                }
                FormIdx::Record(record_id) => {
                    let body = db.record_body(InFile::new(file_id, record_id));
                    Some(body.print(dbi, &form_list, record_id))
                }
                FormIdx::Attribute(attribute_id) => {
                    let attribute = AnyAttribute::Attribute(form_list[attribute_id].clone());
                    let body = db.attribute_body(InFile::new(file_id, attribute_id));
                    Some(body.print(dbi, attribute))
                }
                FormIdx::CompileOption(attribute_id) => {
                    let attribute = AnyAttribute::CompileOption(form_list[attribute_id].clone());
                    let body = db.compile_body(InFile::new(file_id, attribute_id));
                    Some(body.tree_print(attribute))
                }
                FormIdx::PPDirective(pp) => match form_list[pp] {
                    PPDirective::Define(define) => {
                        let body = db.define_body(InFile::new(file_id, define));
                        Some(body.tree_print(&form_list[define]))
                    }
                    _ => None,
                },
                FormIdx::PPCondition(cond_id) => {
                    let condition = &form_list[cond_id];
                    match condition {
                        // If and Elif have condition expression bodies
                        PPCondition::If { .. } | PPCondition::Elif { .. } => {
                            let (body, _) =
                                db.condition_body_with_source(InFile::new(file_id, cond_id))?;
                            Some(body.tree_print(condition))
                        }
                        // Ifdef, Ifndef, Else, Endif are printed without bodies
                        _ => Some(print_condition_simple(dbi, condition)),
                    }
                }
                _ => None,
            }
        })
        .collect::<Vec<_>>()
        .join("")
}

struct Printer<'a> {
    body: &'a FoldBody<'a>,
    expand_macros: bool,
    buf: String,
    indent_level: usize,
    needs_indent: bool,
    include_id: bool,
    source_map: Option<&'a crate::BodySourceMap>,
    current: Option<AnyExprId>,
}

impl<'a> Printer<'a> {
    fn new(body: &'a FoldBody) -> Self {
        Printer {
            body,
            expand_macros: true,
            buf: String::new(),
            indent_level: 0,
            needs_indent: true,
            include_id: true,
            source_map: None,
            current: None,
        }
    }

    fn new_with_strategy(body: &'a FoldBody, strategy: Strategy) -> Self {
        Printer {
            body,
            expand_macros: strategy.macros != MacroStrategy::DoNotExpand,
            buf: String::new(),
            indent_level: 0,
            needs_indent: true,
            include_id: true,
            source_map: None,
            current: None,
        }
    }

    fn new_with_strategy_and_range(
        body: &'a FoldBody,
        strategy: Strategy,
        source_map: &'a crate::BodySourceMap,
    ) -> Self {
        Printer {
            body,
            expand_macros: strategy.macros != MacroStrategy::DoNotExpand,
            buf: String::new(),
            indent_level: 0,
            needs_indent: true,
            include_id: true,
            source_map: Some(source_map),
            current: None,
        }
    }

    fn result(mut self) -> String {
        self.buf.truncate(self.buf.trim_end().len());
        self.buf.push('\n');
        self.buf
    }

    fn result_raw(mut self) -> String {
        self.buf.truncate(self.buf.trim_end().len());
        self.buf
    }

    fn indent(&mut self) {
        self.indent_level += 1;
    }

    fn dedent(&mut self) {
        self.indent_level -= 1;
    }

    fn print_expr(&mut self, expr_id: &ExprId) {
        // Mirror `do_fold_expr`: under `InvisibleParens` the fold descends
        // straight into the inner expression and never visits the `Paren`, so
        // the inner expression reports at its own source position rather than
        // the wrapper's. Recursing the same way here — rather than printing the
        // `Paren` under a corrected id — keeps the printed traversal and the
        // fold's traversal the same shape, which is the whole claim the module
        // makes.
        //
        // Only descents qualify. A `*::MacroCall` under `Expand` is deliberately
        // not handled here: `Index` looks through it, but the fold has no
        // matching descent and reports the expansion under the macro call's own
        // id, so descending here would introduce the very mismatch this removes.
        if self.body.parens == ParenStrategy::InvisibleParens
            && let Expr::Paren { expr: inner } = &self.body.body.exprs[*expr_id]
        {
            let inner = *inner;
            return self.print_expr(&inner);
        }
        self.current = Some(AnyExprId::Expr(*expr_id));
        if self.include_id {
            write!(self, "Expr<{}>:", expr_id.into_raw().into_u32()).ok();
        }
        match &self.body[*expr_id] {
            Expr::Missing => {
                write!(self, "Expr::Missing").ok();
            }
            Expr::Literal(lit) => {
                write!(self, "Literal(").ok();
                self.print_literal(lit);
                write!(self, ")").ok();
            }
            Expr::Var(var) => {
                write!(self, "Expr::Var({})", var.as_name()).ok();
            }
            Expr::Match { lhs, rhs } => {
                self.print_herald("Expr::Match", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| {
                        this.print_pat(lhs);
                    });
                    this.print_labelled("rhs", true, &mut |this| {
                        this.print_expr(rhs);
                    });
                });
            }
            Expr::Tuple { exprs } => {
                self.print_herald("Expr::Tuple", &mut |this| {
                    exprs.iter().for_each(|expr_id| {
                        this.print_expr(expr_id);
                        writeln!(this, ",").ok();
                    });
                });
            }
            Expr::List { exprs, tail } => {
                self.print_herald("Expr::List", &mut |this| {
                    this.print_labelled("exprs", false, &mut |this| {
                        exprs.iter().for_each(|expr_id| {
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                        });
                    });

                    this.print_labelled("tail", false, &mut |this| {
                        if let Some(expr_id) = tail {
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                        }
                    });
                });
            }
            Expr::Binary { segs } => {
                self.print_herald("Expr::Binary", &mut |this| {
                    segs.iter().for_each(|seg| {
                        this.print_bin_segment(seg, |this, expr| {
                            this.print_expr(&expr);
                        });
                        writeln!(this).ok();
                    });
                });
            }
            Expr::UnaryOp { expr, op } => {
                self.print_herald("Expr::UnaryOp", &mut |this| {
                    this.print_expr(expr);
                    writeln!(this).ok();
                    writeln!(this, "{op:?},").ok();
                });
            }
            Expr::BinaryOp { lhs, rhs, op } => {
                self.print_herald("Expr::BinaryOp", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| this.print_expr(lhs));
                    this.print_labelled("rhs", true, &mut |this| this.print_expr(rhs));
                    this.print_labelled("op", true, &mut |this| {
                        write!(this, "{op:?},").ok();
                    });
                });
            }
            Expr::Record {
                name,
                fields,
                default_field,
            } => {
                self.print_herald("Expr::Record", &mut |this| {
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    this.print_record_fields_expr(fields, *default_field);
                });
            }
            Expr::RecordUpdate { expr, name, fields } => {
                self.print_herald("Expr::RecordUpdate", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    this.print_record_fields_expr(fields, None);
                });
            }
            Expr::RecordIndex { name, field } => {
                self.print_herald("Expr::RecordIndex", &mut |this| {
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    writeln!(this, "field: Atom('{}')", field.as_name()).ok();
                });
            }
            Expr::RecordField { expr, name, field } => {
                self.print_herald("Expr::RecordField", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    writeln!(this, "field: Atom('{}')", field.as_name()).ok();
                });
            }
            Expr::NativeRecord { name, fields } => {
                self.print_herald("Expr::NativeRecord", &mut |this| {
                    this.print_native_record_name(name);
                    this.print_labelled("fields", false, &mut |this| {
                        fields.iter().for_each(|(name, expr_id)| {
                            writeln!(this, "Atom('{}'):", name.as_name()).ok();
                            this.indent();
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                            this.dedent();
                        });
                    });
                });
            }
            Expr::NativeRecordUpdate { expr, name, fields } => {
                self.print_herald("Expr::NativeRecordUpdate", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                    this.print_native_record_name(name);
                    this.print_labelled("fields", false, &mut |this| {
                        fields.iter().for_each(|(name, expr_id)| {
                            writeln!(this, "Atom('{}'):", name.as_name()).ok();
                            this.indent();
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                            this.dedent();
                        });
                    });
                });
            }
            Expr::NativeRecordField { expr, name, field } => {
                self.print_herald("Expr::NativeRecordField", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                    this.print_native_record_name(name);
                    writeln!(this, "field: Atom('{}')", field.as_name()).ok();
                });
            }
            Expr::Map { fields } => {
                self.print_herald("Expr::Map", &mut |this| {
                    fields.iter().for_each(|(name, value)| {
                        writeln!(this, "{{").ok();
                        this.indent();
                        this.print_expr(name);
                        writeln!(this, ",").ok();
                        this.print_expr(value);
                        writeln!(this, ",").ok();
                        this.dedent();
                        writeln!(this, "}},").ok();
                    });
                });
            }
            Expr::MapUpdate { expr, fields } => {
                self.print_herald("Expr::MapUpdate", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                    this.print_labelled("fields", false, &mut |this| {
                        fields.iter().for_each(|(name, op, value)| {
                            this.print_expr(name);
                            this.indent();
                            writeln!(this).ok();
                            writeln!(this, "{op:?}").ok();
                            this.print_expr(value);
                            writeln!(this, ",").ok();
                            this.dedent();
                        });
                    });
                });
            }
            Expr::Catch { expr } => {
                self.print_herald("Expr::Catch", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                });
            }
            Expr::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                self.print_herald("Expr::MacroCall", &mut |this| {
                    this.print_labelled("args", false, &mut |this| this.print_exprs(args));
                    this.print_labelled("macro_def", false, &mut |this| {
                        writeln!(this, "{macro_def:?}").ok();
                    });
                    if this.expand_macros {
                        this.print_labelled("expansion", true, &mut |this| {
                            this.print_expr(expansion)
                        });
                    }
                });
            }
            Expr::Call { target, args } => {
                self.print_herald("Expr::Call", &mut |this| {
                    this.print_labelled("target", true, &mut |this1| {
                        this1.print_call_target(target, |this, expr| this.print_expr(expr));
                    });
                    this.print_labelled("args", false, &mut |this| {
                        args.iter().for_each(|expr_id| {
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                        });
                    });
                });
            }
            Expr::Comprehension { builder, exprs } => {
                self.print_herald("Expr::Comprehension", &mut |this| {
                    this.print_labelled("builder", true, &mut |this| {
                        match builder {
                            ComprehensionBuilder::List(exprs) => {
                                this.print_herald("ComprehensionBuilder::List", &mut |this| {
                                    for expr in exprs {
                                        this.print_expr(expr);
                                        writeln!(this).ok();
                                    }
                                });
                            }
                            ComprehensionBuilder::Binary(expr) => {
                                this.print_herald("ComprehensionBuilder::Binary", &mut |this| {
                                    this.print_expr(expr);
                                    writeln!(this).ok();
                                });
                            }
                            ComprehensionBuilder::Map(fields) => {
                                this.print_herald("ComprehensionBuilder::Map", &mut |this| {
                                    for (expr1, expr2) in fields {
                                        this.print_expr(expr1);
                                        writeln!(this).ok();
                                        writeln!(this, "=>").ok();
                                        this.print_expr(expr2);
                                        writeln!(this).ok();
                                    }
                                });
                            }
                        };
                    });

                    this.print_labelled("exprs", false, &mut |this| {
                        exprs.iter().for_each(|expr| {
                            print_comprehension_expr(this, expr);
                            writeln!(this, ",").ok();
                        });
                    });
                });
            }
            Expr::Block { exprs } => {
                self.print_herald("Expr::Block", &mut |this| {
                    exprs.iter().for_each(|expr_id| {
                        this.print_expr(expr_id);
                        writeln!(this, ",").ok();
                    });
                });
            }
            Expr::If { clauses } => {
                self.print_herald("Expr::If", &mut |this| {
                    clauses.iter().for_each(|clause| {
                        this.print_herald("IfClause", &mut |this| {
                            this.print_labelled("guards", false, &mut |this| {
                                this.print_guards(&clause.guards)
                            });
                            this.print_labelled("exprs", false, &mut |this| {
                                this.print_exprs(&clause.exprs)
                            });
                        });
                        writeln!(this).ok();
                    });
                });
            }
            Expr::Case { expr, clauses } => {
                self.print_herald("Expr::Case", &mut |this| {
                    this.print_labelled("expr", true, &mut |this| this.print_expr(expr));
                    this.print_labelled("clauses", false, &mut |this| {
                        clauses.iter().for_each(|clause| {
                            this.print_cr_clause(clause);
                        });
                    });
                });
            }
            Expr::Receive { clauses, after } => {
                self.print_herald("Expr::Receive", &mut |this| {
                    this.print_labelled("clauses", false, &mut |this| {
                        clauses.iter().for_each(|clause| {
                            this.print_cr_clause(clause);
                        });
                    });

                    this.print_labelled("after", false, &mut |this| {
                        if let Some(after) = after {
                            this.print_herald("ReceiveAfter", &mut |this| {
                                this.print_labelled("timeout", true, &mut |this| {
                                    this.print_expr(&after.timeout)
                                });

                                this.print_labelled("exprs", false, &mut |this| {
                                    after.exprs.iter().for_each(|expr_id| {
                                        this.print_expr(expr_id);
                                        writeln!(this, ",").ok();
                                    });
                                });
                            });
                        }
                    });
                });
            }
            Expr::Try {
                exprs,
                of_clauses,
                catch_clauses,
                after,
            } => {
                self.print_herald("Expr::Try", &mut |this| {
                    this.print_labelled("exprs", false, &mut |this| {
                        exprs.iter().for_each(|expr_id| {
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                        });
                    });

                    this.print_labelled("of_clauses", false, &mut |this| {
                        of_clauses.iter().for_each(|clause| {
                            this.print_cr_clause(clause);
                        });
                    });
                    this.print_labelled("catch_clauses", false, &mut |this| {
                        catch_clauses.iter().for_each(|clause| {
                            this.print_catch_clause(clause);
                            writeln!(this, ",").ok();
                        });
                    });

                    this.print_labelled("after", false, &mut |this| {
                        after.iter().for_each(|expr_id| {
                            this.print_expr(expr_id);
                            writeln!(this, ",").ok();
                        });
                    });
                });
            }
            Expr::CaptureFun { target, arity } => {
                self.print_herald("Expr::CaptureFun", &mut |this| {
                    this.print_labelled("target", true, &mut |this1| {
                        this1.print_call_target(target, |this, expr| this.print_expr(expr));
                    });

                    this.print_labelled("arity", true, &mut |this| this.print_expr(arity));
                });
            }
            Expr::Closure { clauses, name } => {
                self.print_herald("Expr::Closure", &mut |this| {
                    this.print_labelled("clauses", false, &mut |this| {
                        clauses.iter().for_each(|clause| {
                            this.print_clause(clause);
                            writeln!(this, ",").ok();
                        });
                    });
                    this.print_labelled("name", false, &mut |this| {
                        if let Some(name) = name {
                            this.print_pat(name);
                            writeln!(this).ok();
                        }
                    });
                });
            }
            Expr::Maybe {
                exprs,
                else_clauses,
            } => {
                self.print_herald("Expr::Maybe", &mut |this| {
                    this.print_labelled("exprs", false, &mut |this| {
                        exprs.iter().for_each(|expr| {
                            this.print_maybe_expr(expr);
                            writeln!(this, ",").ok();
                        });
                    });
                    this.print_labelled("else_clauses", false, &mut |this| {
                        else_clauses.iter().for_each(|clause| {
                            this.print_cr_clause(clause);
                        });
                    });
                });
            }
            Expr::Paren { expr } => {
                self.print_herald("Expr::Paren", &mut |this| {
                    this.print_expr(expr);
                    writeln!(this).ok();
                });
            }
        }
    }

    fn print_pat(&mut self, pat: &PatId) {
        // See `print_expr` — symmetric `Paren` descent on the `Pat` side.
        if self.body.parens == ParenStrategy::InvisibleParens
            && let Pat::Paren { pat: inner } = &self.body.body.pats[*pat]
        {
            let inner = *inner;
            return self.print_pat(&inner);
        }
        self.current = Some(AnyExprId::Pat(*pat));
        if self.include_id {
            write!(self, "Pat<{}>:", pat.into_raw().into_u32()).ok();
        }
        match &self.body[*pat] {
            Pat::Missing => {
                write!(self, "Pat::Missing").ok();
            }
            Pat::Literal(lit) => {
                write!(self, "Literal(").ok();
                self.print_literal(lit);
                write!(self, ")").ok();
            }
            Pat::Var(var) => {
                write!(self, "Pat::Var({})", var.as_name()).ok();
            }
            Pat::Match { lhs, rhs } => {
                self.print_herald("Pat::Match", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| this.print_pat(lhs));
                    this.print_labelled("rhs", true, &mut |this| this.print_pat(rhs));
                });
            }
            Pat::Tuple { pats } => {
                self.print_herald("Pat::Tuple", &mut |this| {
                    pats.iter().for_each(|pat_id| {
                        this.print_pat(pat_id);
                        writeln!(this, ",").ok();
                    });
                });
            }
            Pat::List { pats, tail } => {
                self.print_herald("Pat::List", &mut |this| {
                    this.print_labelled("exprs", false, &mut |this| {
                        pats.iter().for_each(|pat_id| {
                            this.print_pat(pat_id);
                            writeln!(this, ",").ok();
                        });
                    });

                    this.print_labelled("tail", false, &mut |this| {
                        if let Some(pat_id) = tail {
                            this.print_pat(pat_id);
                            writeln!(this, ",").ok();
                        }
                    });
                });
            }
            Pat::Binary { segs } => {
                self.print_herald("Pat::Binary", &mut |this| {
                    segs.iter().for_each(|seg| {
                        this.print_bin_segment(seg, |this, pat| this.print_pat(&pat));
                        writeln!(this).ok();
                    });
                });
            }
            Pat::UnaryOp { pat, op } => {
                self.print_herald("Pat::UnaryOp", &mut |this| {
                    this.print_pat(pat);
                    writeln!(this).ok();
                    writeln!(this, "{op:?},").ok();
                });
            }
            Pat::BinaryOp { lhs, rhs, op } => {
                self.print_herald("Pat::BinaryOp", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| this.print_pat(lhs));
                    this.print_labelled("rhs", true, &mut |this| this.print_pat(rhs));
                    this.print_labelled("op", true, &mut |this| {
                        write!(this, "{op:?},").ok();
                    });
                });
            }
            Pat::Record {
                name,
                fields,
                default_field,
            } => {
                self.print_herald("Pat::Record", &mut |this| {
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    this.print_record_fields_pat(fields, *default_field);
                });
            }
            Pat::RecordIndex { name, field } => {
                self.print_herald("Pat::RecordIndex", &mut |this| {
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    writeln!(this, "field: Atom('{}')", field.as_name()).ok();
                });
            }
            Pat::NativeRecord { name, fields } => {
                self.print_herald("Pat::NativeRecord", &mut |this| {
                    this.print_native_record_name(name);
                    this.print_labelled("fields", false, &mut |this| {
                        fields.iter().for_each(|(name, pat_id)| {
                            writeln!(this, "Atom('{}'):", name.as_name()).ok();
                            this.indent();
                            this.print_pat(pat_id);
                            writeln!(this, ",").ok();
                            this.dedent();
                        });
                    });
                });
            }
            Pat::Map { fields } => {
                self.print_herald("Pat::Map", &mut |this| {
                    fields.iter().for_each(|(name, value)| {
                        writeln!(this, "{{").ok();
                        this.indent();
                        this.print_expr(name);
                        writeln!(this, ",").ok();
                        this.print_pat(value);
                        writeln!(this, ",").ok();
                        this.dedent();
                        writeln!(this, "}},").ok();
                    });
                });
            }
            Pat::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                self.print_herald("Pat::MacroCall", &mut |this| {
                    this.print_labelled("args", false, &mut |this| this.print_exprs(args));
                    this.print_labelled("macro_def", false, &mut |this| {
                        writeln!(this, "{macro_def:?}").ok();
                    });
                    if this.expand_macros {
                        this.print_labelled("expansion", true, &mut |this| {
                            this.print_pat(expansion)
                        });
                    }
                });
            }
            Pat::Paren { pat } => {
                self.print_herald("Pat::Paren", &mut |this| {
                    this.print_pat(pat);
                });
            }
        }
    }

    fn print_term(&mut self, term: &TermId) {
        self.current = Some(AnyExprId::Term(*term));
        match &self.body[*term] {
            Term::Missing => {
                write!(self, "Term::Missing").ok();
            }
            Term::Literal(lit) => {
                write!(self, "Literal(").ok();
                self.print_literal(lit);
                write!(self, ")").ok();
            }
            Term::Binary(bin) => {
                self.print_herald("Term::Binary", &mut |this| {
                    if let Ok(str) = str::from_utf8(bin) {
                        writeln!(this, "<<{str:?}/utf8>>").ok();
                    } else {
                        write!(this, "<<").ok();
                        let mut sep = "";
                        for byte in bin {
                            write!(this, "{sep}{byte}").ok();
                            sep = ", ";
                        }
                        writeln!(this, ">>").ok();
                    }
                });
            }
            Term::Tuple { exprs } => {
                self.print_herald("Term::Tuple", &mut |this| {
                    exprs.iter().for_each(|term_id| {
                        this.print_term(term_id);
                        writeln!(this, ",").ok();
                    });
                });
            }
            Term::List { exprs, tail } => {
                self.print_herald("Term::List", &mut |this| {
                    this.print_labelled("exprs", false, &mut |this| {
                        exprs.iter().for_each(|term_id| {
                            this.print_term(term_id);
                            writeln!(this, ",").ok();
                        });
                    });

                    this.print_labelled("tail", false, &mut |this| {
                        if let Some(term_id) = tail {
                            this.print_term(term_id);
                            writeln!(this, ",").ok();
                        }
                    });
                });
            }
            Term::Map { fields } => {
                self.print_herald("Term::Map", &mut |this| {
                    fields.iter().for_each(|(name, value)| {
                        writeln!(this, "{{").ok();
                        this.indent();
                        this.print_term(name);
                        write!(this, " => ").ok();
                        this.print_term(value);
                        writeln!(this, ",").ok();
                        this.dedent();
                        writeln!(this, "}},").ok();
                    });
                });
            }
            Term::CaptureFun {
                module,
                name,
                arity,
            } => {
                self.print_herald("Term::CaptureFun", &mut |this| {
                    write!(
                        this,
                        "fun {}:{}/{}",
                        module.as_name(),
                        name.as_name(),
                        arity
                    )
                    .ok();
                });
            }
            Term::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                self.print_herald("Term::MacroCall", &mut |this| {
                    this.print_labelled("args", false, &mut |this| this.print_terms(args));
                    this.print_labelled("macro_def", false, &mut |this| {
                        writeln!(this, "{macro_def:?}").ok();
                    });
                    if this.expand_macros {
                        this.print_labelled("expansion", true, &mut |this| {
                            this.print_term(expansion)
                        });
                    }
                });
            }
        }
    }

    fn print_type(&mut self, ty: &TypeExprId) {
        // See `print_expr` — symmetric `Paren` descent on the `TypeExpr` side.
        if self.body.parens == ParenStrategy::InvisibleParens
            && let TypeExpr::Paren { ty: inner } = &self.body.body.type_exprs[*ty]
        {
            let inner = *inner;
            return self.print_type(&inner);
        }
        self.current = Some(AnyExprId::TypeExpr(*ty));
        match &self.body[*ty] {
            TypeExpr::AnnType { var, ty } => {
                self.print_herald("TypeExpr::AnnType", &mut |this| {
                    this.print_labelled("var", true, &mut |this| {
                        write!(this, "{}", var.as_name()).ok();
                    });
                    this.print_labelled("ty", true, &mut |this| this.print_type(ty));
                });
            }
            TypeExpr::BinaryOp { lhs, rhs, op } => {
                self.print_herald("TypeExpr::BinaryOp", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| this.print_type(lhs));
                    this.print_labelled("rhs", true, &mut |this| this.print_type(rhs));
                    this.print_labelled("op", true, &mut |this| {
                        write!(this, "{op:?},").ok();
                    });
                });
            }
            TypeExpr::Call { target, args } => {
                self.print_herald("TypeExpr::Call", &mut |this| {
                    this.print_labelled("target", true, &mut |this1| {
                        this1.print_call_target(target, |this, ty| this.print_type(ty));
                    });
                    this.print_labelled("args", false, &mut |this| {
                        if args.is_empty() {
                            writeln!(this, "()").ok();
                        } else {
                            args.iter().for_each(|ty| {
                                this.print_type(ty);
                                writeln!(this, ",").ok();
                            });
                        }
                    });
                });
            }
            TypeExpr::Fun(fun) => {
                self.print_herald("TypeExpr::Fun", &mut |this| match fun {
                    FunType::Any => {
                        writeln!(this, "FunType::Any").ok();
                    }
                    FunType::AnyArgs { result } => {
                        this.print_herald("FunType::AnyArgs", &mut |this| {
                            this.print_labelled("result", true, &mut |this| {
                                this.print_type(result);
                            });
                        });
                    }
                    FunType::Full { params, result } => {
                        this.print_herald("FunType::Full", &mut |this| {
                            this.print_labelled("params", false, &mut |this| {
                                params.iter().for_each(|ty| {
                                    this.print_type(ty);
                                    writeln!(this, ",").ok();
                                });
                            });
                            this.print_labelled("result", true, &mut |this| {
                                this.print_type(result);
                            });
                        });
                    }
                });
            }
            TypeExpr::List(list) => {
                self.print_herald("TypeExpr::Fun", &mut |this| match list {
                    ListType::Empty => {
                        writeln!(this, "ListType::Empty").ok();
                    }
                    ListType::Regular(ty) => {
                        this.print_herald("ListType::Regular", &mut |this| {
                            this.print_type(ty);
                        });
                    }
                    ListType::NonEmpty(ty) => {
                        this.print_herald("ListType::NonEmpty", &mut |this| {
                            this.print_type(ty);
                        });
                    }
                });
            }
            TypeExpr::Literal(lit) => {
                write!(self, "Literal(").ok();
                self.print_literal(lit);
                write!(self, ")").ok();
            }
            TypeExpr::Map { fields } => {
                self.print_herald("TypeExpr::Map", &mut |this| {
                    fields.iter().for_each(|(name, op, value)| {
                        this.print_type(name);
                        this.indent();
                        writeln!(this).ok();
                        writeln!(this, "{op:?}").ok();
                        this.print_type(value);
                        writeln!(this, ",").ok();
                        this.dedent();
                    });
                });
            }
            TypeExpr::Missing => {
                write!(self, "TypeExpr::Missing").ok();
            }
            TypeExpr::Union { types } => {
                self.print_herald("TypeExpr::Union", &mut |this| {
                    types.iter().for_each(|ty| {
                        this.print_type(ty);
                        writeln!(this, ",").ok();
                    });
                });
            }
            TypeExpr::Range { lhs, rhs } => {
                self.print_herald("TypeExpr::Range", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| {
                        this.print_type(lhs);
                    });
                    this.print_labelled("rhs", true, &mut |this| {
                        this.print_type(rhs);
                    });
                });
            }
            TypeExpr::Record { name, fields } => {
                self.print_herald("TypeExpr::Record", &mut |this| {
                    writeln!(this, "name: Atom('{}')", name.as_name()).ok();
                    this.print_labelled("fields", false, &mut |this| {
                        fields.iter().for_each(|(name, ty)| {
                            writeln!(this, "Atom('{}'):", name.as_name()).ok();
                            this.indent();
                            this.print_type(ty);
                            writeln!(this, ",").ok();
                            this.dedent();
                        });
                    });
                });
            }
            TypeExpr::NativeRecord { name, fields } => {
                self.print_herald("TypeExpr::NativeRecord", &mut |this| {
                    this.print_native_record_name(name);
                    this.print_labelled("fields", false, &mut |this| {
                        fields.iter().for_each(|(name, ty)| {
                            writeln!(this, "Atom('{}'):", name.as_name()).ok();
                            this.indent();
                            this.print_type(ty);
                            writeln!(this, ",").ok();
                            this.dedent();
                        });
                    });
                });
            }
            TypeExpr::Tuple { args } => {
                self.print_herald("TypeExpr::Tuple", &mut |this| {
                    args.iter().for_each(|ty| {
                        this.print_type(ty);
                        writeln!(this, ",").ok();
                    });
                });
            }
            TypeExpr::UnaryOp { type_expr, op } => {
                self.print_herald("TypeExpr::UnaryOp", &mut |this| {
                    this.print_type(type_expr);
                    writeln!(this).ok();
                    writeln!(this, "{op:?},").ok();
                });
            }
            TypeExpr::Var(var) => {
                write!(self, "TypeExpr::Var({})", var.as_name()).ok();
            }
            TypeExpr::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                self.print_herald("TypeExpr::MacroCall", &mut |this| {
                    this.print_labelled("args", false, &mut |this| this.print_type_exprs(args));
                    this.print_labelled("macro_def", false, &mut |this| {
                        writeln!(this, "{macro_def:?}").ok();
                    });
                    if this.expand_macros {
                        this.print_labelled("expansion", true, &mut |this| {
                            this.print_type(expansion)
                        });
                    }
                });
            }
            TypeExpr::Paren { ty } => {
                self.print_herald("TypeExpr::Paren", &mut |this| {
                    this.print_type(ty);
                });
            }
            TypeExpr::Bitstring { m, n } => {
                write!(self, "TypeExpr::Bitstring({m}, {n})").ok();
            }
        }
    }

    fn print_literal(&mut self, lit: &Literal) {
        match lit {
            Literal::String(string) => write!(self, "String({string:?})"),
            Literal::Char(char) => write!(self, "Char(${char})"),
            Literal::Atom(atom) => write!(self, "Atom('{}')", atom.as_name()),
            Literal::Integer(int) => write!(self, "Integer({})", int.value), // TODO: other base
            Literal::Float(float) => write!(self, "Float({})", f64::from_bits(*float)),
        }
        .ok();
    }

    fn print_clause(&mut self, clause: &Clause) {
        self.print_herald("Clause", &mut |this| {
            this.print_labelled("pats", false, &mut |this| {
                for pat_id in clause.pats.iter() {
                    this.print_pat(pat_id);
                    writeln!(this, ",").ok();
                }
            });
            this.print_labelled("guards", false, &mut |this| {
                this.print_guards(&clause.guards);
            });
            this.print_labelled("exprs", false, &mut |this| {
                this.print_exprs(&clause.exprs);
            });
        });
    }

    fn print_cr_clause(&mut self, clause: &CRClause) {
        self.print_herald("CRClause", &mut |this| {
            this.print_labelled("pat", true, &mut |this| {
                this.print_pat(&clause.pat);
            });
            this.print_labelled("guards", false, &mut |this| {
                this.print_guards(&clause.guards);
            });
            this.print_labelled("exprs", false, &mut |this| {
                this.print_exprs(&clause.exprs);
            });
        });
        writeln!(self).ok();
    }

    fn print_catch_clause(&mut self, clause: &CatchClause) {
        self.print_herald("CatchClause", &mut |this| {
            this.print_labelled("class", false, &mut |this| {
                if let Some(class) = clause.class {
                    this.print_pat(&class);
                    writeln!(this).ok();
                }
            });
            this.print_labelled("reason", true, &mut |this| {
                this.print_pat(&clause.reason);
            });
            this.print_labelled("stack", false, &mut |this| {
                if let Some(stack) = clause.stack {
                    this.print_pat(&stack);
                    writeln!(this).ok();
                }
            });
            this.print_labelled("guards", false, &mut |this| {
                this.print_guards(&clause.guards);
            });
            this.print_labelled("exprs", false, &mut |this| {
                this.print_exprs(&clause.exprs);
            });
        });
    }

    fn print_guards(&mut self, guards: &Guards) {
        if !guards.is_empty() {
            for guard_clause in guards {
                self.print_labelled("guard", false, &mut |this| {
                    for expr in guard_clause {
                        this.print_expr(expr);
                        writeln!(this, ",").ok();
                    }
                });
            }
        }
    }

    fn print_exprs(&mut self, exprs: &[ExprId]) {
        for expr_id in exprs {
            self.print_expr(expr_id);
            writeln!(self, ",").ok();
        }
    }

    fn print_type_exprs(&mut self, types: &[TypeExprId]) {
        for type_id in types {
            self.print_type(type_id);
            writeln!(self, ",").ok();
        }
    }

    fn print_terms(&mut self, terms: &[TermId]) {
        for term_id in terms {
            self.print_term(term_id);
            writeln!(self, ",").ok();
        }
    }

    fn print_native_record_name(&mut self, name: &NativeRecordName) {
        match name {
            NativeRecordName::Anon => {
                writeln!(self, "name: #_").ok();
            }
            NativeRecordName::Qualified { module, name } => {
                writeln!(self, "name: #{}:{}", module.as_name(), name.as_name()).ok();
            }
        }
    }

    fn print_herald(&mut self, label: &str, print: &mut dyn FnMut(&mut Self)) {
        let range = self
            .current
            .and_then(|id| self.source_map.and_then(|sm| sm.any(id)))
            .map(|es| es.range().range);

        if let Some(r) = range {
            writeln!(self, "{label} {{ (range: {r:?})").ok();
        } else {
            writeln!(self, "{label} {{").ok();
        }
        self.indent();
        print(self);
        self.dedent();
        write!(self, "}}").ok();
    }

    fn print_herald_parens(&mut self, label: &str, print: &mut dyn FnMut(&mut Self)) {
        writeln!(self, "{label}(").ok();
        self.indent();
        print(self);
        self.dedent();
        write!(self, ")").ok();
    }

    fn print_labelled(
        &mut self,
        label: &str,
        final_newline: bool,
        print: &mut dyn FnMut(&mut Self),
    ) {
        writeln!(self, "{label}").ok();
        self.indent();
        print(self);
        if final_newline {
            writeln!(self).ok();
        }
        self.dedent();
    }

    fn print_bin_segment<T: Copy>(&mut self, seg: &BinarySeg<T>, print: fn(&mut Self, T)) {
        self.print_herald("BinarySeg", &mut |this| {
            writeln!(this, "elem").ok();
            this.indent();
            print(this, seg.elem);
            writeln!(this).ok();
            this.dedent();
            writeln!(this, "size").ok();
            this.indent();
            if let Some(size) = seg.size {
                writeln!(this, "Some(").ok();
                this.print_expr(&size);
                writeln!(this, ")").ok();
            } else {
                writeln!(this, "None").ok();
            }
            this.dedent();
            writeln!(this, "tys").ok();
            this.indent();
            for &ty in &seg.tys {
                writeln!(this, "{},", ty.as_name()).ok();
            }
            this.dedent();
            writeln!(this, "unit").ok();
            this.indent();
            if let Some(unit) = seg.unit {
                writeln!(this, "{unit}").ok();
            };
            this.dedent();
        });
    }

    fn print_call_target<T>(&mut self, target: &CallTarget<T>, print: impl Fn(&mut Self, &T)) {
        match target {
            CallTarget::Local { name } => {
                self.print_herald("CallTarget::Local", &mut |this| {
                    print(this, name);
                    writeln!(this).ok();
                });
            }
            CallTarget::Remote { module, name, .. } => {
                self.print_herald("CallTarget::Remote", &mut |this| {
                    print(this, module);
                    writeln!(this).ok();
                    print(this, name);
                    writeln!(this).ok();
                });
            }
        }
    }

    fn print_maybe_expr(&mut self, expr: &MaybeExpr) {
        match expr {
            MaybeExpr::Cond { lhs, rhs } => {
                self.print_herald("MaybeExpr::Cond", &mut |this| {
                    this.print_labelled("lhs", true, &mut |this| this.print_pat(lhs));
                    this.print_labelled("rhs", true, &mut |this| this.print_expr(rhs));
                });
            }
            MaybeExpr::Expr(expr) => {
                self.print_herald_parens("MaybeExpr::Expr", &mut |this| {
                    this.print_expr(expr);
                    writeln!(this).ok();
                });
            }
        }
    }

    fn print_args<T>(&mut self, name: &str, exprs: &[T], print: impl Fn(&mut Self, &T)) {
        write!(self, "{name}(").ok();
        let mut sep = "";
        for expr in exprs {
            write!(self, "{sep}").ok();
            sep = ", ";
            print(self, expr);
        }
        write!(self, ")").ok();
    }

    fn print_record_fields(&mut self, fields: &[RecordFieldBody]) {
        for field in fields {
            self.print_record_field_body(field);
            writeln!(self, ",").ok();
        }
    }

    fn print_record_fields_expr(
        &mut self,
        fields: &[(NamedAtom, ExprId)],
        default_field: Option<ExprId>,
    ) {
        self.print_labelled("fields", false, &mut |this| {
            fields.iter().for_each(|(name, expr_id)| {
                writeln!(this, "Atom('{}'):", name.as_name()).ok();
                this.indent();
                this.print_expr(expr_id);
                writeln!(this, ",").ok();
                this.dedent();
            });
        });
        if let Some(df) = default_field {
            self.print_labelled("default_field", false, &mut |this| {
                this.print_expr(&df);
                writeln!(this, ",").ok();
            });
        }
    }

    fn print_record_fields_pat(
        &mut self,
        fields: &[(NamedAtom, PatId)],
        default_field: Option<PatId>,
    ) {
        self.print_labelled("fields", false, &mut |this| {
            fields.iter().for_each(|(name, pat_id)| {
                writeln!(this, "Atom('{}'):", name.as_name()).ok();
                this.indent();
                this.print_pat(pat_id);
                writeln!(this, ",").ok();
                this.dedent();
            });
        });
        if let Some(df) = default_field {
            self.print_labelled("default_field", false, &mut |this| {
                this.print_pat(&df);
                writeln!(this, ",").ok();
            });
        }
    }

    fn print_record_field_body(&mut self, field: &RecordFieldBody) {
        self.print_herald("RecordFieldBody", &mut |this| {
            this.print_labelled("field_id", true, &mut |this| {
                this.print_record_field(&field.field_id);
            });
            this.print_labelled("expr", false, &mut |this| {
                if let Some(expr) = field.expr {
                    this.print_expr(&expr);
                    writeln!(this, ",").ok();
                };
            });
            this.print_labelled("ty", false, &mut |this| {
                if let Some(ty) = field.ty {
                    this.print_type(&ty);
                    writeln!(this, ",").ok();
                };
            });
        });
    }

    fn print_record_field(&mut self, field: &RecordFieldId) {
        write!(self, "{field:?}").ok();
    }
}

fn print_comprehension_expr(this: &mut Printer<'_>, expr: &ComprehensionExpr) {
    match expr {
        ComprehensionExpr::BinGenerator { pat, expr, strict } => {
            this.print_herald("ComprehensionExpr::BinGenerator", &mut |this| {
                this.print_pat(pat);
                writeln!(this).ok();
                this.print_expr(expr);
                writeln!(this).ok();
                writeln!(format!("strict: {strict}")).ok();
            });
        }
        ComprehensionExpr::ListGenerator { pat, expr, strict } => {
            this.print_herald("ComprehensionExpr::ListGenerator", &mut |this| {
                this.print_pat(pat);
                writeln!(this).ok();
                this.print_expr(expr);
                writeln!(this).ok();
                writeln!(format!("strict: {strict}")).ok();
            });
        }
        ComprehensionExpr::Expr(expr) => {
            this.print_herald("ComprehensionExpr::Expr", &mut |this| {
                this.print_expr(expr);
                writeln!(this).ok();
            });
        }
        ComprehensionExpr::MapGenerator {
            key,
            value,
            expr,
            strict,
        } => {
            this.print_herald("ComprehensionExpr::MapGenerator", &mut |this| {
                this.print_pat(key);
                writeln!(this, " :=").ok();
                this.print_pat(value);
                writeln!(this, " <-").ok();
                this.print_expr(expr);
                writeln!(this).ok();
                writeln!(format!("strict: {strict}")).ok();
            });
        }
        ComprehensionExpr::Zip(exprs) => {
            this.print_herald("ComprehensionExpr::Zip", &mut |this| {
                exprs.iter().for_each(|expr| {
                    print_comprehension_expr(this, expr);
                    writeln!(this, ",").ok();
                });
            });
        }
    };
}

impl fmt::Write for Printer<'_> {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        for line in s.split_inclusive('\n') {
            if self.needs_indent {
                if !self.buf.ends_with('\n') {
                    self.buf.push('\n');
                }
                for _ in 0..self.indent_level {
                    self.buf.push_str("    ");
                }
                self.needs_indent = false;
            }

            self.buf.push_str(line);
            self.needs_indent = line.ends_with('\n');
        }

        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use elp_base_db::fixture::WithFixture;
    use expect_test::Expect;
    use expect_test::expect;

    use crate::InFile;
    use crate::Strategy;
    use crate::body::tree_print::print_form_list;
    use crate::db::DefDatabase;
    use crate::fold::MacroStrategy;
    use crate::fold::ParenStrategy;
    use crate::test_db::TestDB;

    #[track_caller]
    fn check(fixture: &str, expect: Expect) {
        let strategy = Strategy {
            macros: MacroStrategy::ExpandButIncludeMacroCall,
            parens: ParenStrategy::VisibleParens,
        };
        check_with_strategy(strategy, fixture, expect);
    }

    #[track_caller]
    fn check_with_strategy(strategy: Strategy, fixture: &str, expect: Expect) {
        let (db, file_id) = TestDB::with_single_file(fixture);
        let pretty = print_form_list(&db, file_id, strategy);
        expect.assert_eq(pretty.trim_start());
    }

    #[track_caller]
    fn check_function(fixture: &str, expect: Expect) {
        let (db, file_id) = TestDB::with_single_file(fixture);
        let def_map = db.def_map(file_id);
        let mut functions = def_map.get_functions();
        let (_, function) = functions
            .next()
            .expect("fixture should define one function");
        assert!(
            functions.next().is_none(),
            "fixture should define one function"
        );
        let body = db.function_body(InFile::new(file_id, function.function_id));
        expect.assert_eq(&body.tree_print(Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        }));
    }

    #[test]
    fn function_with_written_clauses() {
        check_function(
            r#"
            p(a) -> first;
            p(b) -> second.
            "#,
            expect![[r#"
                function: p/1
                Clause {
                    pats
                        Pat<0>:Literal(Atom('a')),
                    guards
                    exprs
                        Expr<1>:Literal(Atom('first')),
                };
                Clause {
                    pats
                        Pat<0>:Literal(Atom('b')),
                    guards
                    exprs
                        Expr<1>:Literal(Atom('second')),
                }.
            "#]],
        );
    }

    #[test]
    fn function_with_macro_generated_clauses() {
        check_function(
            r#"
            -define(CLAUSES, p(a) -> first; p(b) -> second).
            ?CLAUSES.
            "#,
            expect![[r#"
                function: p/1
                Clause {
                    pats
                        Pat<0>:Literal(Atom('a')),
                    guards
                    exprs
                        Expr<1>:Literal(Atom('first')),
                };
                Clause {
                    pats
                        Pat<1>:Literal(Atom('b')),
                    guards
                    exprs
                        Expr<3>:Literal(Atom('second')),
                }.
            "#]],
        );
    }

    #[test]
    fn function_with_written_and_macro_generated_clauses() {
        check_function(
            r#"
            -define(MIDDLE, p(b) -> second; p(c) -> third).
            p(a) -> first;
            ?MIDDLE;
            p(d) -> last.
            "#,
            expect![[r#"
                function: p/1
                Clause {
                    pats
                        Pat<0>:Literal(Atom('a')),
                    guards
                    exprs
                        Expr<1>:Literal(Atom('first')),
                };
                Clause {
                    pats
                        Pat<0>:Literal(Atom('b')),
                    guards
                    exprs
                        Expr<1>:Literal(Atom('second')),
                };
                Clause {
                    pats
                        Pat<1>:Literal(Atom('c')),
                    guards
                    exprs
                        Expr<3>:Literal(Atom('third')),
                };
                Clause {
                    pats
                        Pat<0>:Literal(Atom('d')),
                    guards
                    exprs
                        Expr<1>:Literal(Atom('last')),
                }.
            "#]],
        );
    }

    #[test]
    fn term_via_attribute_tuple() {
        check(
            r#"
            -compile({blah}).
            "#,
            expect![[r#"
                -compile(
                    Term::Tuple {
                        Literal(Atom('blah')),
                    }
                ).
            "#]],
        );
    }

    #[test]
    fn term_via_attribute_list() {
        check(
            r#"
            -compile(["blah",foo|$b]).
            "#,
            expect![[r#"
                -compile(
                    Term::List {
                        exprs
                            Literal(String(Normal("blah"))),
                            Literal(Atom('foo')),
                        tail
                            Literal(Char($b)),
                    }
                ).
            "#]],
        );
    }

    #[test]
    fn term_via_attribute_map() {
        check(
            r#"
            -compile(#{ xx => 5.3, yy => 3}).
            "#,
            expect![[r#"
                -compile(
                    Term::Map {
                        {
                            Literal(Atom('xx')) => Literal(Float(5.3)),
                        },
                        {
                            Literal(Atom('yy')) => Literal(Integer(3)),
                        },
                    }
                ).
            "#]],
        );
    }

    #[test]
    fn term_via_attribute_capture_fun() {
        check(
            r#"
            -compile({fun foo/1, fun mod:foo/1}).
            "#,
            expect![[r#"
                -compile(
                    Term::Tuple {
                        Term::Missing,
                        Term::CaptureFun {
                            fun mod:foo/1},
                    }
                ).
            "#]],
        );
    }

    #[test]
    fn term_via_attribute_capture_binary() {
        check(
            r#"
            -compile({<<"abc">>,
                      <<"abc", "def">>,
                      <<$a, $b, $c>>,
                      <<1, 2, 3, -1>>
                      }).
            "#,
            expect![[r#"
                -compile(
                    Term::Tuple {
                        Term::Binary {
                            <<"abc"/utf8>>
                        },
                        Term::Binary {
                            <<"abcdef"/utf8>>
                        },
                        Term::Binary {
                            <<"abc"/utf8>>
                        },
                        Term::Binary {
                            <<1, 2, 3, 255>>
                        },
                    }
                ).
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_tuple() {
        check(
            r#"
            foo() -> {a, 1}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<3>:Expr::Tuple {
                            Expr<1>:Literal(Atom('a')),
                            Expr<2>:Literal(Integer(1)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_match() {
        check(
            r#"
            foo() -> A = $b.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<2>:Expr::Match {
                            lhs
                                Pat<0>:Pat::Var(A)
                            rhs
                                Expr<1>:Literal(Char($b))
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_list() {
        check(
            r#"
            foo() -> [A, b | 2.1].
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<4>:Expr::List {
                            exprs
                                Expr<1>:Expr::Var(A),
                                Expr<2>:Literal(Atom('b')),
                            tail
                                Expr<3>:Literal(Float(2.1)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_binary() {
        check(
            r#"
            foo() -> <<+1/integer-little-unit:8>>.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<6>:Expr::Binary {
                            BinarySeg {
                                elem
                                    Expr<2>:Expr::UnaryOp {
                                        Expr<1>:Literal(Integer(1))
                                        Plus,
                                    }
                                size
                                    None
                                tys
                                    integer,
                                    little,
                                unit
                                    8
                            }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_record() {
        check(
            r#"
            foo() -> #record{field = 3, bar = 5 }.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<6>:Expr::Record {
                            name: Atom('record')
                            fields
                                Atom('field'):
                                    Expr<2>:Literal(Integer(3)),
                                Atom('bar'):
                                    Expr<4>:Literal(Integer(5)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_record_update() {
        check(
            r#"
            foo() -> Name#record{field = undefined}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<5>:Expr::RecordUpdate {
                            expr
                                Expr<1>:Expr::Var(Name)
                            name: Atom('record')
                            fields
                                Atom('field'):
                                    Expr<3>:Literal(Atom('undefined')),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_record_index() {
        check(
            r#"
            foo() -> #rec.name.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<3>:Expr::RecordIndex {
                            name: Atom('rec')
                            field: Atom('name')
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_record_field() {
        check(
            r#"
            foo() -> Name#record.field.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<4>:Expr::RecordField {
                            expr
                                Expr<1>:Expr::Var(Name)
                            name: Atom('record')
                            field: Atom('field')
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_map() {
        check(
            r#"
            foo() -> #{ foo => a + 3, bar => $v }.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<7>:Expr::Map {
                            {
                                Expr<1>:Literal(Atom('foo')),
                                Expr<4>:Expr::BinaryOp {
                                    lhs
                                        Expr<2>:Literal(Atom('a'))
                                    rhs
                                        Expr<3>:Literal(Integer(3))
                                    op
                                        ArithOp(Add),
                                },
                            },
                            {
                                Expr<5>:Literal(Atom('bar')),
                                Expr<6>:Literal(Char($v)),
                            },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_map_update() {
        check(
            r#"
            foo() -> #{a => b}#{a := b, c => d}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<8>:Expr::MapUpdate {
                            expr
                                Expr<3>:Expr::Map {
                                    {
                                        Expr<1>:Literal(Atom('a')),
                                        Expr<2>:Literal(Atom('b')),
                                    },
                                }
                            fields
                                Expr<4>:Literal(Atom('a'))
                                    Exact
                                    Expr<5>:Literal(Atom('b')),
                                Expr<6>:Literal(Atom('c'))
                                    Assoc
                                    Expr<7>:Literal(Atom('d')),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_catch() {
        check(
            r#"
            foo() -> catch 1 + 2.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<4>:Expr::Catch {
                            expr
                                Expr<3>:Expr::BinaryOp {
                                    lhs
                                        Expr<1>:Literal(Integer(1))
                                    rhs
                                        Expr<2>:Literal(Integer(2))
                                    op
                                        ArithOp(Add),
                                }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_macrocall() {
        check(
            r#"
            -define(EXPR(X), 1 + X).
            foo() -> ?EXPR(2).
            "#,
            expect![[r#"
                -define(EXPR/1,
                    Expr<2>:Expr::BinaryOp {
                        lhs
                            Expr<0>:Literal(Integer(1))
                        rhs
                            Expr<1>:Expr::Var(X)
                        op
                            ArithOp(Add),
                    }
                ).
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<5>:Expr::MacroCall {
                            args
                                Expr<4>:Literal(Integer(2)),
                            macro_def
                                Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                            expansion
                                Expr<3>:Expr::BinaryOp {
                                    lhs
                                        Expr<1>:Literal(Integer(1))
                                    rhs
                                        Expr<2>:Literal(Integer(2))
                                    op
                                        ArithOp(Add),
                                }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_call_mfa() {
        check(
            r#"
            foo() -> baz:bar(3,X).
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<5>:Expr::Call {
                            target
                                CallTarget::Remote {
                                    Expr<1>:Literal(Atom('baz'))
                                    Expr<2>:Literal(Atom('bar'))
                                }
                            args
                                Expr<3>:Literal(Integer(3)),
                                Expr<4>:Expr::Var(X),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_call_fa() {
        check(
            r#"
            foo() -> bar(3,X).
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<4>:Expr::Call {
                            target
                                CallTarget::Local {
                                    Expr<1>:Literal(Atom('bar'))
                                }
                            args
                                Expr<2>:Literal(Integer(3)),
                                Expr<3>:Expr::Var(X),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_comprehension() {
        check(
            r#"
            foo() ->
                [X || X <- List, X >= 5].
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<6>:Expr::Comprehension {
                            builder
                                ComprehensionBuilder::List {
                                    Expr<1>:Expr::Var(X)
                                }
                            exprs
                                ComprehensionExpr::ListGenerator {
                                    Pat<0>:Pat::Var(X)
                                    Expr<2>:Expr::Var(List)
                                },
                                ComprehensionExpr::Expr {
                                    Expr<5>:Expr::BinaryOp {
                                        lhs
                                            Expr<3>:Expr::Var(X)
                                        rhs
                                            Expr<4>:Literal(Integer(5))
                                        op
                                            CompOp(Ord { ordering: Greater, strict: false }),
                                    }
                                },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_comprehension_binary() {
        check(
            r#"
            foo() ->
                << Byte || <<Byte>> <= Bytes, Byte >= 5>>.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<6>:Expr::Comprehension {
                            builder
                                ComprehensionBuilder::Binary {
                                    Expr<1>:Expr::Var(Byte)
                                }
                            exprs
                                ComprehensionExpr::BinGenerator {
                                    Pat<1>:Pat::Binary {
                                        BinarySeg {
                                            elem
                                                Pat<0>:Pat::Var(Byte)
                                            size
                                                None
                                            tys
                                            unit
                                        }
                                    }
                                    Expr<2>:Expr::Var(Bytes)
                                },
                                ComprehensionExpr::Expr {
                                    Expr<5>:Expr::BinaryOp {
                                        lhs
                                            Expr<3>:Expr::Var(Byte)
                                        rhs
                                            Expr<4>:Literal(Integer(5))
                                        op
                                            CompOp(Ord { ordering: Greater, strict: false }),
                                    }
                                },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_map_comprehension() {
        check(
            r#"
            foo() ->
              #{KK => VV || KK := VV <- Map}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<4>:Expr::Comprehension {
                            builder
                                ComprehensionBuilder::Map {
                                    Expr<1>:Expr::Var(KK)
                                    =>
                                    Expr<2>:Expr::Var(VV)
                                }
                            exprs
                                ComprehensionExpr::MapGenerator {
                                    Pat<0>:Pat::Var(KK) :=
                                    Pat<1>:Pat::Var(VV) <-
                                    Expr<3>:Expr::Var(Map)
                                },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_map_comprehension_exact_is_missing() {
        // `:=` in map comprehension template is invalid;
        // the erlang_service will report the error.
        check(
            r#"
            foo() ->
              #{KK := VV || KK := VV <- Map}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<1>:Expr::Missing,
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_zip_comprehension() {
        check(
            r#"
            foo() ->
              [{X,Y} || X <- [1,2,3] && Y <- [4,5,6] ].
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<12>:Expr::Comprehension {
                            builder
                                ComprehensionBuilder::List {
                                    Expr<3>:Expr::Tuple {
                                        Expr<1>:Expr::Var(X),
                                        Expr<2>:Expr::Var(Y),
                                    }
                                }
                            exprs
                                ComprehensionExpr::Zip {
                                    ComprehensionExpr::ListGenerator {
                                        Pat<0>:Pat::Var(X)
                                        Expr<7>:Expr::List {
                                            exprs
                                                Expr<4>:Literal(Integer(1)),
                                                Expr<5>:Literal(Integer(2)),
                                                Expr<6>:Literal(Integer(3)),
                                            tail
                                        }
                                    },
                                    ComprehensionExpr::ListGenerator {
                                        Pat<1>:Pat::Var(Y)
                                        Expr<11>:Expr::List {
                                            exprs
                                                Expr<8>:Literal(Integer(4)),
                                                Expr<9>:Literal(Integer(5)),
                                                Expr<10>:Literal(Integer(6)),
                                            tail
                                        }
                                    },
                                },
                        },
                }.
            "#]],
        );
    }
    #[test]
    fn expr_via_fun_block() {
        check(
            r#"
            foo() -> begin 1, 2 end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<3>:Expr::Block {
                            Expr<1>:Literal(Integer(1)),
                            Expr<2>:Literal(Integer(2)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_if() {
        check(
            r#"
            foo() ->
                if is_atom(X) -> ok;
                   true -> error
                end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<8>:Expr::If {
                            IfClause {
                                guards
                                    guard
                                        Expr<4>:Expr::Call {
                                            target
                                                CallTarget::Remote {
                                                    Expr<2>:Literal(Atom('erlang'))
                                                    Expr<1>:Literal(Atom('is_atom'))
                                                }
                                            args
                                                Expr<3>:Expr::Var(X),
                                        },
                                exprs
                                    Expr<5>:Literal(Atom('ok')),
                            }
                            IfClause {
                                guards
                                    guard
                                        Expr<6>:Literal(Atom('true')),
                                exprs
                                    Expr<7>:Literal(Atom('error')),
                            }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_case() {
        check(
            r#"
             foo() ->
                 case 1 + 2 of
                     X when X andalso true; X =< 100, X >= 5 -> ok;
                     _ -> error
                 end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<15>:Expr::Case {
                            expr
                                Expr<3>:Expr::BinaryOp {
                                    lhs
                                        Expr<1>:Literal(Integer(1))
                                    rhs
                                        Expr<2>:Literal(Integer(2))
                                    op
                                        ArithOp(Add),
                                }
                            clauses
                                CRClause {
                                    pat
                                        Pat<0>:Pat::Var(X)
                                    guards
                                        guard
                                            Expr<6>:Expr::BinaryOp {
                                                lhs
                                                    Expr<4>:Expr::Var(X)
                                                rhs
                                                    Expr<5>:Literal(Atom('true'))
                                                op
                                                    LogicOp(And { lazy: true }),
                                            },
                                        guard
                                            Expr<9>:Expr::BinaryOp {
                                                lhs
                                                    Expr<7>:Expr::Var(X)
                                                rhs
                                                    Expr<8>:Literal(Integer(100))
                                                op
                                                    CompOp(Ord { ordering: Less, strict: false }),
                                            },
                                            Expr<12>:Expr::BinaryOp {
                                                lhs
                                                    Expr<10>:Expr::Var(X)
                                                rhs
                                                    Expr<11>:Literal(Integer(5))
                                                op
                                                    CompOp(Ord { ordering: Greater, strict: false }),
                                            },
                                    exprs
                                        Expr<13>:Literal(Atom('ok')),
                                }
                                CRClause {
                                    pat
                                        Pat<1>:Pat::Var(_)
                                    guards
                                    exprs
                                        Expr<14>:Literal(Atom('error')),
                                }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_receive() {
        check(
            r#"
             foo() ->
                 receive
                     ok when true -> ok;
                     _ -> error
                 after Timeout -> timeout
                 end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<6>:Expr::Receive {
                            clauses
                                CRClause {
                                    pat
                                        Pat<0>:Literal(Atom('ok'))
                                    guards
                                        guard
                                            Expr<1>:Literal(Atom('true')),
                                    exprs
                                        Expr<2>:Literal(Atom('ok')),
                                }
                                CRClause {
                                    pat
                                        Pat<1>:Pat::Var(_)
                                    guards
                                    exprs
                                        Expr<3>:Literal(Atom('error')),
                                }
                            after
                                ReceiveAfter {
                                    timeout
                                        Expr<4>:Expr::Var(Timeout)
                                    exprs
                                        Expr<5>:Literal(Atom('timeout')),
                                }},
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_try() {
        check(
            r#"
             foo() ->
                 try 1, 2 of
                     _ -> ok
                 catch
                     Pat when true -> ok;
                     error:undef:Stack -> Stack
                 after
                     ok
                 end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<8>:Expr::Try {
                            exprs
                                Expr<1>:Literal(Integer(1)),
                                Expr<2>:Literal(Integer(2)),
                            of_clauses
                                CRClause {
                                    pat
                                        Pat<0>:Pat::Var(_)
                                    guards
                                    exprs
                                        Expr<3>:Literal(Atom('ok')),
                                }
                            catch_clauses
                                CatchClause {
                                    class
                                    reason
                                        Pat<1>:Pat::Var(Pat)
                                    stack
                                    guards
                                        guard
                                            Expr<4>:Literal(Atom('true')),
                                    exprs
                                        Expr<5>:Literal(Atom('ok')),
                                },
                                CatchClause {
                                    class
                                        Pat<2>:Literal(Atom('error'))
                                    reason
                                        Pat<3>:Literal(Atom('undef'))
                                    stack
                                        Pat<4>:Pat::Var(Stack)
                                    guards
                                    exprs
                                        Expr<6>:Expr::Var(Stack),
                                },
                            after
                                Expr<7>:Literal(Atom('ok')),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_capture_fun() {
        check(
            r#"
             foo() ->
                 fun foo/1,
                 fun mod:foo/1,
                 fun Mod:Foo/Arity.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<3>:Expr::CaptureFun {
                            target
                                CallTarget::Local {
                                    Expr<1>:Literal(Atom('foo'))
                                }
                            arity
                                Expr<2>:Literal(Integer(1))
                        },
                        Expr<7>:Expr::CaptureFun {
                            target
                                CallTarget::Remote {
                                    Expr<4>:Literal(Atom('mod'))
                                    Expr<5>:Literal(Atom('foo'))
                                }
                            arity
                                Expr<6>:Literal(Integer(1))
                        },
                        Expr<11>:Expr::CaptureFun {
                            target
                                CallTarget::Remote {
                                    Expr<8>:Expr::Var(Mod)
                                    Expr<9>:Expr::Var(Foo)
                                }
                            arity
                                Expr<10>:Expr::Var(Arity)
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_closure() {
        check(
            r#"
             foo() ->
                 fun (ok) -> ok;
                     (error) -> error
                 end,
                 fun Named() -> Named() end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<3>:Expr::Closure {
                            clauses
                                Clause {
                                    pats
                                        Pat<0>:Literal(Atom('ok')),
                                    guards
                                    exprs
                                        Expr<1>:Literal(Atom('ok')),
                                },
                                Clause {
                                    pats
                                        Pat<1>:Literal(Atom('error')),
                                    guards
                                    exprs
                                        Expr<2>:Literal(Atom('error')),
                                },
                            name
                        },
                        Expr<6>:Expr::Closure {
                            clauses
                                Clause {
                                    pats
                                    guards
                                    exprs
                                        Expr<5>:Expr::Call {
                                            target
                                                CallTarget::Local {
                                                    Expr<4>:Expr::Var(Named)
                                                }
                                            args
                                        },
                                },
                            name
                                Pat<2>:Pat::Var(Named)
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_maybe() {
        check(
            r#"
             foo() ->
               maybe
                   {ok, A} ?= a(),
                   true = A >= 0,
                   A
               else
                   error -> error;
                   Other when Other == 0 -> error
               end.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<14>:Expr::Maybe {
                            exprs
                                MaybeExpr::Cond {
                                    lhs
                                        Pat<2>:Pat::Tuple {
                                            Pat<0>:Literal(Atom('ok')),
                                            Pat<1>:Pat::Var(A),
                                        }
                                    rhs
                                        Expr<2>:Expr::Call {
                                            target
                                                CallTarget::Local {
                                                    Expr<1>:Literal(Atom('a'))
                                                }
                                            args
                                        }
                                },
                                MaybeExpr::Expr(
                                    Expr<7>:Expr::Match {
                                        lhs
                                            Pat<3>:Literal(Atom('true'))
                                        rhs
                                            Expr<6>:Expr::BinaryOp {
                                                lhs
                                                    Expr<4>:Expr::Var(A)
                                                rhs
                                                    Expr<5>:Literal(Integer(0))
                                                op
                                                    CompOp(Ord { ordering: Greater, strict: false }),
                                            }
                                    }
                                ),
                                MaybeExpr::Expr(
                                    Expr<8>:Expr::Var(A)
                                ),
                            else_clauses
                                CRClause {
                                    pat
                                        Pat<4>:Literal(Atom('error'))
                                    guards
                                    exprs
                                        Expr<9>:Literal(Atom('error')),
                                }
                                CRClause {
                                    pat
                                        Pat<5>:Pat::Var(Other)
                                    guards
                                        guard
                                            Expr<12>:Expr::BinaryOp {
                                                lhs
                                                    Expr<10>:Expr::Var(Other)
                                                rhs
                                                    Expr<11>:Literal(Integer(0))
                                                op
                                                    CompOp(Eq { strict: false, negated: false }),
                                            },
                                    exprs
                                        Expr<13>:Literal(Atom('error')),
                                }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_via_fun_missing() {
        check(
            r#"
             foo(a:b) -> a:b.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<2>:Pat::Missing,
                    guards
                    exprs
                        Expr<3>:Expr::Missing,
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_match() {
        check(
            r#"
             foo(A = 4) -> ok.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<2>:Pat::Match {
                            lhs
                                Pat<0>:Pat::Var(A)
                            rhs
                                Pat<1>:Literal(Integer(4))
                        },
                    guards
                    exprs
                        Expr<1>:Literal(Atom('ok')),
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_list() {
        check(
            r#"
             foo([A,4|X]) -> ok.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<3>:Pat::List {
                            exprs
                                Pat<0>:Pat::Var(A),
                                Pat<1>:Literal(Integer(4)),
                            tail
                                Pat<2>:Pat::Var(X),
                        },
                    guards
                    exprs
                        Expr<1>:Literal(Atom('ok')),
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_unary_op() {
        check(
            r#"
             foo(X = +1) -> ok.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<3>:Pat::Match {
                            lhs
                                Pat<0>:Pat::Var(X)
                            rhs
                                Pat<2>:Pat::UnaryOp {
                                    Pat<1>:Literal(Integer(1))
                                    Plus,
                                }
                        },
                    guards
                    exprs
                        Expr<1>:Literal(Atom('ok')),
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_binary_op() {
        check(
            r#"
             foo(X + 4) -> ok.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<2>:Pat::BinaryOp {
                            lhs
                                Pat<0>:Pat::Var(X)
                            rhs
                                Pat<1>:Literal(Integer(4))
                            op
                                ArithOp(Add),
                        },
                    guards
                    exprs
                        Expr<1>:Literal(Atom('ok')),
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_record() {
        check(
            r#"
             foo(#rec{f=X, g=Y}) -> ok.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<2>:Pat::Record {
                            name: Atom('rec')
                            fields
                                Atom('f'):
                                    Pat<0>:Pat::Var(X),
                                Atom('g'):
                                    Pat<1>:Pat::Var(Y),
                        },
                    guards
                    exprs
                        Expr<4>:Literal(Atom('ok')),
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_record_index() {
        check(
            r#"
             foo(#rec.f) -> ok.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::RecordIndex {
                            name: Atom('rec')
                            field: Atom('f')
                        },
                    guards
                    exprs
                        Expr<3>:Literal(Atom('ok')),
                }.
            "#]],
        );
    }

    #[test]
    fn pat_via_fun_map() {
        check(
            r#"
             foo(#{1 + 2 := 3 + 4}) -> #{a => b}.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<3>:Pat::Map {
                            {
                                Expr<3>:Expr::BinaryOp {
                                    lhs
                                        Expr<1>:Literal(Integer(1))
                                    rhs
                                        Expr<2>:Literal(Integer(2))
                                    op
                                        ArithOp(Add),
                                },
                                Pat<2>:Pat::BinaryOp {
                                    lhs
                                        Pat<0>:Literal(Integer(3))
                                    rhs
                                        Pat<1>:Literal(Integer(4))
                                    op
                                        ArithOp(Add),
                                },
                            },
                        },
                    guards
                    exprs
                        Expr<6>:Expr::Map {
                            {
                                Expr<4>:Literal(Atom('a')),
                                Expr<5>:Literal(Atom('b')),
                            },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn type_nominal() {
        check(
            r#"
             -nominal foo() :: ok.
            "#,
            expect![[r#"
                -nominal foo() :: Literal(Atom('ok')).
            "#]],
        );
    }

    #[test]
    fn type_opaque() {
        check(
            r#"
             -opaque foo() :: ok.
            "#,
            expect![[r#"
                -opaque foo() :: Literal(Atom('ok')).
            "#]],
        );
    }

    #[test]
    fn type_binary_op() {
        check(
            r#"
             -type foo() :: 1 + 1.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::BinaryOp {
                    lhs
                        Literal(Integer(1))
                    rhs
                        Literal(Integer(1))
                    op
                        ArithOp(Add),
                }.
            "#]],
        );
    }

    #[test]
    fn type_call() {
        check(
            r#"
             -type local(A) :: local(A | integer()).
             -type remote(A) :: module:remote(A | integer()).
            "#,
            expect![[r#"
                -type local(A) :: TypeExpr::Call {
                    target
                        CallTarget::Local {
                            Literal(Atom('local'))
                        }
                    args
                        TypeExpr::Union {
                            TypeExpr::Var(A),
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('integer'))
                                    }
                                args
                                    ()
                            },
                        },
                }.

                -type remote(A) :: TypeExpr::Call {
                    target
                        CallTarget::Remote {
                            Literal(Atom('module'))
                            Literal(Atom('remote'))
                        }
                    args
                        TypeExpr::Union {
                            TypeExpr::Var(A),
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('integer'))
                                    }
                                args
                                    ()
                            },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn type_fun() {
        check(
            r#"
            -type foo1() :: fun().
            -type foo2() :: fun(() -> ok).
            -type foo3() :: fun((a, b) -> ok).
            -type foo4() :: fun((...) -> ok).
            "#,
            expect![[r#"
                -type foo1() :: TypeExpr::Fun {
                    FunType::Any
                }.

                -type foo2() :: TypeExpr::Fun {
                    FunType::Full {
                        params
                        result
                            Literal(Atom('ok'))
                    }}.

                -type foo3() :: TypeExpr::Fun {
                    FunType::Full {
                        params
                            Literal(Atom('a')),
                            Literal(Atom('b')),
                        result
                            Literal(Atom('ok'))
                    }}.

                -type foo4() :: TypeExpr::Fun {
                    FunType::AnyArgs {
                        result
                            Literal(Atom('ok'))
                    }}.
            "#]],
        );
    }

    #[test]
    fn type_list() {
        check(
            r#"
            -type foo() :: [foo].
            -type bar() :: [bar, ...].
            -type baz() :: [].
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::Fun {
                    ListType::Regular {
                        Literal(Atom('foo'))}}.

                -type bar() :: TypeExpr::Fun {
                    ListType::NonEmpty {
                        Literal(Atom('bar'))}}.

                -type baz() :: TypeExpr::Fun {
                    ListType::Empty
                }.
            "#]],
        );
    }

    #[test]
    fn type_map() {
        check(
            r#"
            -type foo() :: #{a => b, c := d}.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::Map {
                    Literal(Atom('a'))
                        Assoc
                        Literal(Atom('b')),
                    Literal(Atom('c'))
                        Exact
                        Literal(Atom('d')),
                }.
            "#]],
        );
    }

    #[test]
    fn type_range() {
        check(
            r#"
            -type foo() :: 1..100.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::Range {
                    lhs
                        Literal(Integer(1))
                    rhs
                        Literal(Integer(100))
                }.
            "#]],
        );
    }

    #[test]
    fn type_record() {
        check(
            r#"
            //- expect_parse_errors
            -type foo1() :: #record{}.
            -type foo2(B) :: #record{a :: integer(), b :: B}.
            -type foo3() :: #record{a ::}.
            "#,
            expect![[r#"
                -type foo1() :: TypeExpr::Record {
                    name: Atom('record')
                    fields
                }.

                -type foo2(B) :: TypeExpr::Record {
                    name: Atom('record')
                    fields
                        Atom('a'):
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('integer'))
                                    }
                                args
                                    ()
                            },
                        Atom('b'):
                            TypeExpr::Var(B),
                }.

                -type foo3() :: TypeExpr::Record {
                    name: Atom('record')
                    fields
                        Atom('a'):
                            TypeExpr::Missing,
                }.
            "#]],
        );
    }

    #[test]
    fn type_tuple() {
        check(
            r#"
            -type foo() :: {a, b, c}.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::Tuple {
                    Literal(Atom('a')),
                    Literal(Atom('b')),
                    Literal(Atom('c')),
                }.
            "#]],
        );
    }

    #[test]
    fn type_unary_op() {
        check(
            r#"
            -type foo() :: -1.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::UnaryOp {
                    Literal(Integer(1))
                    Minus,
                }.
            "#]],
        );
    }

    #[test]
    fn type_ann_type() {
        check(
            r#"
            -type foo() :: A :: any().
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::AnnType {
                    var
                        A
                    ty
                        TypeExpr::Call {
                            target
                                CallTarget::Remote {
                                    Literal(Atom('erlang'))
                                    Literal(Atom('any'))
                                }
                            args
                                ()
                        }
                }.
            "#]],
        );
    }

    // ---------------------------------

    #[test]
    fn simple_spec() {
        check(
            r#"
             -spec foo() -> ok.
             "#,
            expect![[r#"
                -spec foo
                    () ->
                        Literal(Atom('ok')).
            "#]],
        );
    }

    #[test]
    fn simple_callback() {
        check(
            r#"
             -callback foo() -> ok.
             "#,
            expect![[r#"
                -callback foo
                    () ->
                        Literal(Atom('ok')).
            "#]],
        );
    }

    #[test]
    fn multi_sig_spec() {
        check(
            r#"
            -spec foo(atom()) -> atom();
                     (integer()) -> integer().
            "#,
            expect![[r#"
                -spec foo
                    (
                        TypeExpr::Call {
                            target
                                CallTarget::Remote {
                                    Literal(Atom('erlang'))
                                    Literal(Atom('atom'))
                                }
                            args
                                ()
                        }
                    ) ->
                        TypeExpr::Call {
                            target
                                CallTarget::Remote {
                                    Literal(Atom('erlang'))
                                    Literal(Atom('atom'))
                                }
                            args
                                ()
                        };
                    (
                        TypeExpr::Call {
                            target
                                CallTarget::Remote {
                                    Literal(Atom('erlang'))
                                    Literal(Atom('integer'))
                                }
                            args
                                ()
                        }
                    ) ->
                        TypeExpr::Call {
                            target
                                CallTarget::Remote {
                                    Literal(Atom('erlang'))
                                    Literal(Atom('integer'))
                                }
                            args
                                ()
                        }.
            "#]],
        );
    }

    #[test]
    fn ann_var_spec() {
        check(
            r#"
             -spec foo(A :: any()) -> ok.
            "#,
            expect![[r#"
                -spec foo
                    (
                        TypeExpr::AnnType {
                            var
                                A
                            ty
                                TypeExpr::Call {
                                    target
                                        CallTarget::Remote {
                                            Literal(Atom('erlang'))
                                            Literal(Atom('any'))
                                        }
                                    args
                                        ()
                                }
                        }
                    ) ->
                        Literal(Atom('ok')).
            "#]],
        );
    }

    #[test]
    fn guarded_spec() {
        check(
            r#"
             -spec foo(A) -> A
                 when A :: any().
            "#,
            expect![[r#"
                -spec foo
                    (
                        TypeExpr::Var(A)
                    ) ->
                        TypeExpr::Var(A)
                    when
                        A ::
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('any'))
                                    }
                                args
                                    ()
                            }.
            "#]],
        );
    }

    #[test]
    fn parens_top_level() {
        let fixture = r#"
             foo(((A))) -> ((3)).
            "#;
        check_with_strategy(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(A),
                    guards
                    exprs
                        Expr<1>:Literal(Integer(3)),
                }.
            "#]],
        );

        check_with_strategy(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::VisibleParens,
            },
            fixture,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<2>:Pat::Paren {
                            Pat<1>:Pat::Paren {
                                Pat<0>:Pat::Var(A)}},
                    guards
                    exprs
                        Expr<3>:Expr::Paren {
                            Expr<2>:Expr::Paren {
                                Expr<1>:Literal(Integer(3))
                            }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn parens() {
        let fixture = r#"
             foo(A) -> {((3))}.
            "#;
        check_with_strategy(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(A),
                    guards
                    exprs
                        Expr<4>:Expr::Tuple {
                            Expr<1>:Literal(Integer(3)),
                        },
                }.
            "#]],
        );

        check_with_strategy(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::VisibleParens,
            },
            fixture,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(A),
                    guards
                    exprs
                        Expr<4>:Expr::Tuple {
                            Expr<3>:Expr::Paren {
                                Expr<2>:Expr::Paren {
                                    Expr<1>:Literal(Integer(3))
                                }
                            },
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn top_level_macro() {
        // Note: we currently lower a macro as an Expr only.
        // We have special processing in lower_clause_or_macro_body
        // to deal with top level macros, at the ast level.
        check(
            r#"
             -define(FOO(X), baz() -> X).
             -define(BAR(X), {X}).
             ?FOO(42).
             foo() -> ?BAR(42).
            "#,
            expect![[r#"
                -define(FOO/1,
                    Expr<0>:Expr::Missing
                ).

                -define(BAR/1,
                    Expr<1>:Expr::Tuple {
                        Expr<0>:Expr::Var(X),
                    }
                ).
                function: baz/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<2>:Literal(Integer(42)),
                }.
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<4>:Expr::MacroCall {
                            args
                                Expr<3>:Literal(Integer(42)),
                            macro_def
                                Some(InFile { file_id: FileId(0), value: Idx::<Define>(1) })
                            expansion
                                Expr<2>:Expr::Tuple {
                                    Expr<1>:Literal(Integer(42)),
                                }
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn top_level_forms() {
        check(
            r#"
            //- expect_parse_errors
             -module(main).
             bug
             -compile([export_all]).
             -wild('foo').
             -type foo() :: ok.
             -spec bar() -> ok.
             bar() -> ok.
             -callback baz() -> ok.
             -record(rec, {f}).
            "#,
            expect![[r#"
                -compile(
                    Term::List {
                        exprs
                            Literal(Atom('export_all')),
                        tail
                    }
                ).

                -wild(foo).

                -type foo() :: Literal(Atom('ok')).

                -spec bar
                    () ->
                        Literal(Atom('ok')).
                function: bar/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<1>:Literal(Atom('ok')),
                }.

                -callback baz
                    () ->
                        Literal(Atom('ok')).

                -record(rec, {
                    f
                }).
            "#]],
        );
    }

    #[test]
    fn condition_if_simple() {
        check(
            r#"
            -if(true).
            -endif.
            "#,
            expect![[r#"
                -if(
                    Expr<0>:Literal(Atom('true'))
                ).
                -endif.
            "#]],
        );
    }

    #[test]
    fn condition_if_expression() {
        check(
            r#"
            -if(1 + 2 > 3).
            -endif.
            "#,
            expect![[r#"
                -if(
                    Expr<4>:Expr::BinaryOp {
                        lhs
                            Expr<2>:Expr::BinaryOp {
                                lhs
                                    Expr<0>:Literal(Integer(1))
                                rhs
                                    Expr<1>:Literal(Integer(2))
                                op
                                    ArithOp(Add),
                            }
                        rhs
                            Expr<3>:Literal(Integer(3))
                        op
                            CompOp(Ord { ordering: Greater, strict: true }),
                    }
                ).
                -endif.
            "#]],
        );
    }

    #[test]
    fn condition_elif() {
        check(
            r#"
            -if(false).
            -elif(true).
            -endif.
            "#,
            expect![[r#"
                -if(
                    Expr<0>:Literal(Atom('false'))
                ).

                -elif(
                    Expr<0>:Literal(Atom('true'))
                ).
                -endif.
            "#]],
        );
    }

    #[test]
    fn condition_ifdef_else() {
        check(
            r#"
            -ifdef(FOO).
            -else.
            -endif.
            "#,
            expect![[r#"
                -ifdef('FOO').
                -else.
                -endif.
            "#]],
        );
    }

    #[test]
    fn condition_ifndef() {
        check(
            r#"
            -ifndef(BAR).
            -endif.
            "#,
            expect![[r#"
                -ifndef('BAR').
                -endif.
            "#]],
        );
    }

    // -----------------------------------------------------------------
    // Native records (EEP 79)

    #[test]
    fn expr_native_record_qualified_create() {
        check(
            r#"
            foo() -> #mod:name{a = 1, b = 2}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<7>:Expr::NativeRecord {
                            name: #mod:name
                            fields
                                Atom('a'):
                                    Expr<3>:Literal(Integer(1)),
                                Atom('b'):
                                    Expr<5>:Literal(Integer(2)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_native_record_qualified_update() {
        check(
            r#"
            foo(X) -> X#mod:name{a = 1}.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(X),
                    guards
                    exprs
                        Expr<6>:Expr::NativeRecordUpdate {
                            expr
                                Expr<1>:Expr::Var(X)
                            name: #mod:name
                            fields
                                Atom('a'):
                                    Expr<4>:Literal(Integer(1)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_native_record_qualified_field_access() {
        check(
            r#"
            foo(X) -> X#mod:name.field.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(X),
                    guards
                    exprs
                        Expr<5>:Expr::NativeRecordField {
                            expr
                                Expr<1>:Expr::Var(X)
                            name: #mod:name
                            field: Atom('field')
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_native_record_anon_create() {
        check(
            r#"
            foo() -> #_{a = 1, b = 2}.
            "#,
            expect![[r#"
                function: foo/0
                Clause {
                    pats
                    guards
                    exprs
                        Expr<5>:Expr::NativeRecord {
                            name: #_
                            fields
                                Atom('a'):
                                    Expr<1>:Literal(Integer(1)),
                                Atom('b'):
                                    Expr<3>:Literal(Integer(2)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_native_record_anon_update() {
        check(
            r#"
            foo(X) -> X#_{a = 1}.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(X),
                    guards
                    exprs
                        Expr<4>:Expr::NativeRecordUpdate {
                            expr
                                Expr<1>:Expr::Var(X)
                            name: #_
                            fields
                                Atom('a'):
                                    Expr<2>:Literal(Integer(1)),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn expr_native_record_anon_field_access() {
        check(
            r#"
            foo(X) -> X#_.field.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<0>:Pat::Var(X),
                    guards
                    exprs
                        Expr<3>:Expr::NativeRecordField {
                            expr
                                Expr<1>:Expr::Var(X)
                            name: #_
                            field: Atom('field')
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn pat_native_record_qualified() {
        check(
            r#"
            foo(#mod:name{a = A, b = B}) -> {A, B}.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<2>:Pat::NativeRecord {
                            name: #mod:name
                            fields
                                Atom('a'):
                                    Pat<0>:Pat::Var(A),
                                Atom('b'):
                                    Pat<1>:Pat::Var(B),
                        },
                    guards
                    exprs
                        Expr<7>:Expr::Tuple {
                            Expr<5>:Expr::Var(A),
                            Expr<6>:Expr::Var(B),
                        },
                }.
            "#]],
        );
    }

    #[test]
    fn pat_native_record_anon() {
        check(
            r#"
            foo(#_{a = A}) -> A.
            "#,
            expect![[r#"
                function: foo/1
                Clause {
                    pats
                        Pat<1>:Pat::NativeRecord {
                            name: #_
                            fields
                                Atom('a'):
                                    Pat<0>:Pat::Var(A),
                        },
                    guards
                    exprs
                        Expr<2>:Expr::Var(A),
                }.
            "#]],
        );
    }

    #[test]
    fn type_native_record_qualified() {
        check(
            r#"
            -type foo() :: #mod:name{a :: integer(), b :: atom()}.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::NativeRecord {
                    name: #mod:name
                    fields
                        Atom('a'):
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('integer'))
                                    }
                                args
                                    ()
                            },
                        Atom('b'):
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('atom'))
                                    }
                                args
                                    ()
                            },
                }.
            "#]],
        );
    }

    #[test]
    fn type_native_record_anon() {
        check(
            r#"
            -type foo() :: #_{a :: integer()}.
            "#,
            expect![[r#"
                -type foo() :: TypeExpr::NativeRecord {
                    name: #_
                    fields
                        Atom('a'):
                            TypeExpr::Call {
                                target
                                    CallTarget::Remote {
                                        Literal(Atom('erlang'))
                                        Literal(Atom('integer'))
                                    }
                                args
                                    ()
                            },
                }.
            "#]],
        );
    }
}
