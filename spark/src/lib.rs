use std::{collections::{HashMap, HashSet}, mem, path::PathBuf};

use arena::Arena;
use diagnostic::{DiagnosticError, DiagnosticSink, FileId, SourceMap, Span, error, symbol::{SymbolDisplay, SymbolTable}};
use parse::{FunArg, FunName, FunSig, ImportItem, Item, ItemFun, ItemNativeFun, ItemNativeType, ItemStruct, LanternFile, MatchPattern, MatchStmt, PassStmt, ReturnStmt, Stmt as PStmt, StructField, UsingItems, ValDeclaration, WhileStmt, expr::{BinaryOperator, Expr as PExpr, ExprArray, ExprBinary, ExprField, ExprFunCall, ExprIndex, ExprLambda, ExprMethodCall, ExprParen, ExprStruct, ExprUnary}, lex::{self, TokenKind}};

use crate::{def::{LanternFunction, LanternStruct, LanternStructField}, diagnostics::*, expr::{Expr, ExprKind, Literal, LogicalOperation}, module::{FunctionExports, Module, ModuleDependency, ModuleImport, ModuleRegistry, PendingBody, TypeExports}, native::{BOOL_NATIVE, BYTE_NATIVE, FLOAT_NATIVE, FromDefError, INT_NATIVE, NativeFun, STR_NATIVE}, scope::{Globals, PassBehavior, Scope, ScopeBehavior, ScopeKind}, stmt::{IfBranch, IfStmt, Stmt}, ty::{LanternType, TypeContext, TypeId}};

pub mod ty;
pub mod scope;
pub mod module;
pub mod stmt;
pub mod expr;
pub mod def;
pub mod native;
pub mod diagnostics;

pub static ENTRYPOINT_NAME: &str = "main";

pub fn lower<'t>(
    file: LanternFile,
    arena: &'t Arena<LanternType<'t>>,
    symbol_table: &mut SymbolTable,
    source_map: &mut SourceMap,
) -> (Option<Spark<'t>>, DiagnosticSink) {
    let mut lighter = Lighter::new(symbol_table, source_map, arena);
    let entrypoint = lighter.lower_package(file);
    lighter.compile(entrypoint)
}

#[non_exhaustive]
#[derive(Debug)]
pub struct Spark<'t> {
    pub globals: Globals<'t>,
    pub entrypoint: usize,
    pub tcx: TypeContext<'t>,
}

#[derive(Debug)]
pub struct Lighter<'a, 's, 't> {
    globals: Globals<'t>,
    sink: DiagnosticSink,
    symbol_table: &'s mut SymbolTable,
    source_map: &'a mut SourceMap,
    tcx: TypeContext<'t>,
    modules: ModuleRegistry<'t>,
}

impl<'a, 's, 't> Lighter<'a, 's, 't> {
    pub fn new(symbol_table: &'s mut SymbolTable, source_map: &'a mut SourceMap, arena: &'t Arena<LanternType<'t>>) -> Self {
        Self {
            globals: Globals::new(),
            sink: DiagnosticSink::new(),
            symbol_table,
            source_map,
            tcx: TypeContext::new(arena),
            modules: ModuleRegistry::new(),
        }
    }

    pub fn compile(self, entrypoint: usize) -> (Option<Spark<'t>>, DiagnosticSink) {
        if self.sink.fatal() {
            (None, self.sink)
        } else {
            (Some(Spark { globals: self.globals, entrypoint, tcx: self.tcx }), self.sink)
        }
    }

    pub fn lower_package(&mut self, root: LanternFile) -> usize {
        let source = root.source;
        self.load_modules(root);
        self.resolve_modules_since(0);

        self.globals.entrypoint.unwrap_or_else(|| {
            self.emit(NoEntrypoint(Span::new_single(source, 1, 1)));
            0
        })
    }

    fn resolve_modules_since(&mut self, start_index: usize) {
        self.for_each_module(start_index, |this, module| {
            let types = this.resolve_types(&mut module.file.items, &mut module.scope);
            module.exports.types = types;
        });
        self.for_each_module(start_index, |this, module| {
            for dep in &mut module.deps {
                if dep.file == module.file.source {
                    this.emit(SelfImport(dep.import.span()));
                } else {
                    this.import_types_into(&mut module.scope, dep);
                }
            }
        });
        self.for_each_module(start_index, |this, module| {
            let (bodies, funs) = this.build_types_and_funs(mem::take(&mut module.file.items), &mut module.scope);
            module.pending_bodies = bodies;
            module.exports.funs = funs;
        });
        self.for_each_module(start_index, |this, module| {
            for dep in &module.deps {
                if dep.file != module.file.source {
                    this.import_funs_into(&mut module.scope, dep);
                }
                // self import diagnostic already emitted
            }
        });
        for i in start_index..self.modules.len() {
            let file = self.modules.index(i).expect("module size does not shrink");
            let Some((pending_bodies, scope)) = self.modules.take_bodies(file, &self.tcx) else { continue; };
            self.lower_fun_bodies(pending_bodies, &scope);
            self.modules.put_scope(file, scope);
        }
    }

    fn for_each_module(&mut self, start: usize, mut f: impl FnMut(&mut Self, &mut Module<'t>)) {
        for i in start..self.modules.len() {
            let file = self.modules.index(i).expect("module size does not shrink");
            let Some(mut module) = self.modules.take(file) else { continue; };
            f(self, &mut module);
            self.modules.put_back(module);
        }
    }

    fn load_modules(&mut self, root: LanternFile) {
        let mut seen = HashSet::new();
        seen.insert(root.source);
        let mut queue = Vec::new();
        let deps = self.scan_deps(&root.items, &mut queue, &mut seen);
        self.modules.insert(Module::new_root(root, deps, &self.tcx));
        while let Some(file) = queue.pop() {
            let deps = self.scan_deps(&file.items, &mut queue, &mut seen);
            self.modules.insert(Module::new(file, deps, &self.tcx));
        }
    }

    fn scan_deps(&mut self, items: &[Item], queue: &mut Vec<LanternFile>, seen: &mut HashSet<FileId>) -> Vec<ModuleDependency> {
        let mut deps = Vec::new();
        for item in items {
            if let Item::Using(item_using) = item {
                let path_span = item_using.path.span();
                let mut path_buf = PathBuf::new();
                for item in &item_using.path.items {
                    path_buf.push(self.symbol_table.resolve(item.0));
                }
                path_buf.set_extension("la");
                let file_id = match self.source_map.load(&path_buf) {
                    Ok(file_id) => file_id,
                    Err(err) => {
                        error!(in self.sink; path_span => "{err}");
                        continue;
                    }
                };
                if seen.insert(file_id) {
                    let file = match parse::parse(file_id, &self.source_map.get_source(file_id).1, self.symbol_table) {
                        Ok(file) => file,
                        Err(diagnostic) => {
                            self.sink.emit(diagnostic);
                            continue;
                        }
                    };
                    queue.push(file);
                }
                let import = match &item_using.items {
                    UsingItems::Glob => ModuleImport::Glob(item_using.span()),
                    UsingItems::Items(names) => {
                        let items = names.iter().map(|name| (name.clone(), false)).collect();
                        ModuleImport::Items(items, item_using.span())
                    }
                    UsingItems::Named => {
                        error!(in self.sink; item_using.span() => "named imports are currently not supported");
                        continue;
                    }
                };
                deps.push(ModuleDependency::new(file_id, import));
            }
        }

        deps
    }

    fn resolve_toplevel(&mut self, stmts: &mut Vec<PStmt>, scope: &mut Scope<'_, 't>) {
        let mut items = stmts
            .extract_if(.., |stmt| matches!(stmt, PStmt::Item(_)))
            .map(|stmt| match stmt {
                PStmt::Item(item) => item,
                _ => unreachable!(),
            })
            .collect();
        let _ = self.resolve_types(&mut items, scope);

        let start_index = self.modules.len();
        let mut seen = HashSet::from_iter(self.modules.files());
        let mut queue = Vec::new();
        let deps = self.scan_deps(&items, &mut queue, &mut seen);
        if !queue.is_empty() {
            while let Some(file) = queue.pop() {
                let deps = self.scan_deps(&file.items, &mut queue, &mut seen);
                self.modules.insert(Module::new(file, deps, &self.tcx));
            }
            self.resolve_modules_since(start_index);
        }
        for mut dep in deps {
            self.import_types_into(scope, &mut dep);
            self.import_funs_into(scope, &dep);
        }

        let (funs, _) = self.build_types_and_funs(items, scope);
        self.lower_fun_bodies(funs, scope);
    }

    fn import_types_into(&mut self, scope: &mut Scope<'_, 't>, dep: &mut ModuleDependency) {
        let Some(module) = self.modules.get(dep.file) else { return; };
        match dep.import {
            ModuleImport::Glob(span) => {
                for duplicate in scope.import_all_types(&module.exports.types) {
                    self.emit(StructAlreadyDeclared(duplicate, span));
                }
            }
            ModuleImport::Items(ref mut items, _) => {
                let type_exports = &module.exports.types.types;
                for (import, found_type) in items {
                    if let ImportItem::Ident(ident, _) = import && let Some(item) = type_exports.get(&ident.0).copied() {
                        if scope.insert_item(ident.0, item).is_none() {
                            self.sink.emit(StructAlreadyDeclared(ident.0, ident.span()).into_diagnostic(self.symbol_table));
                        }
                        *found_type = true;
                    }
                }
            }
        }
    }

    fn import_funs_into(&mut self, scope: &mut Scope<'_, 't>, dep: &ModuleDependency) {
        let Some(module) = self.modules.get(dep.file) else { return; };
        match dep.import {
            ModuleImport::Glob(span) => {
                for duplicate in scope.import_all_funs(&module.exports.funs) {
                    // TODO: DiagnosticError impl for this error
                    error!(in self.sink; span => "function `{}` already declared", duplicate.display(self.symbol_table));
                }
            }
            ModuleImport::Items(ref items, _) => {
                for (import, found_type) in items {
                    match import {
                        ImportItem::Associated(ty, ident) => {
                            let base = match LanternType::resolve(ty, scope, &self.tcx) {
                                Ok(ty) => ty,
                                Err(diagnostic) => {
                                    self.sink.emit(diagnostic);
                                    continue;
                                }
                            };
                            // TypeId hashes by address
                            #[allow(clippy::mutable_key_type)]
                            let associated = &module.exports.funs.associated;
                            if let Some(associated) = associated.get(&base).and_then(|funs| funs.get(&ident.0)) {
                                if scope.insert_associated(base, ident.0, associated.clone()).is_none() {
                                    let fun_name = FunName { base: Some(ty.clone()), ident: *ident };
                                    self.sink.emit(FunAlreadyDeclared(fun_name).into_diagnostic(self.symbol_table));
                                }
                            } else {
                                self.sink.emit(UnknownAssociated { ident: *ident, ty: base }.into_diagnostic(self.symbol_table));
                            }
                        }
                        ImportItem::Ident(ident, star) => {
                            if let Some(fun) = module.exports.funs.funs.get(&ident.0) {
                                if scope.insert_function(ident.0, fun.clone()).is_none() {
                                    let fun_name = FunName { base: None, ident: *ident };
                                    self.sink.emit(FunAlreadyDeclared(fun_name).into_diagnostic(self.symbol_table));
                                }
                            } else if !found_type {
                                self.sink.emit(ItemNotFound(*ident).into_diagnostic(self.symbol_table));
                            }

                            if let Some(star) = star {
                                let Some(base) = scope.item(ident.0) else {
                                    self.sink.emit(ItemNotFound(*ident).into_diagnostic(self.symbol_table));
                                    continue;
                                };
                                let associated_funs = module.exports.funs.associated.get(&base);
                                for (name, fun) in associated_funs.into_iter().flatten() {
                                    if scope.insert_associated(base, *name, fun.clone()).is_none() {
                                        // TODO: DiagnosticError impl for this error
                                        error!(in self.sink;
                                            star.span() => "function `{}.{}` already declared",
                                            ident.display(self.symbol_table),
                                            name.display(self.symbol_table),
                                        );
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    #[must_use]
    pub fn lower_stmts(&mut self, mut stmts: Vec<PStmt>, mut scope: Scope<'_, 't>) -> (Vec<Stmt<'t>>, ScopeBehavior<'t>) {
        let mut spark_stmts = Vec::new();

        self.resolve_toplevel(&mut stmts, &mut scope);

        for stmt in stmts {
            match stmt {
                PStmt::Item(_) => {}
                PStmt::IfStmt(if_stmt) => spark_stmts.push(Stmt::If(self.check_if(if_stmt, &mut scope))),
                PStmt::MatchStmt(MatchStmt { expr, arms, .. }) => {
                    let span = expr.span();
                    let expr = self.lower_expr(expr, &mut scope);
                    let inner = match *expr.ty {
                        LanternType::Optional(inner) => inner,
                        LanternType::Error => self.tcx.error(),
                        _ => {
                            self.emit(CannotMatch { ty: expr.ty, span });
                            self.tcx.error()
                        }
                    };

                    let mut some_arm = None;
                    let mut none_arm = None;
                    let mut overall_behavior = None;

                    for arm in arms {
                        match arm.pat {
                            MatchPattern::Ident(ident) => {
                                if some_arm.is_some() {
                                    self.emit(UnreachableArm(arm.span()));
                                }

                                let mut block_scope = scope.child_block();
                                let some_local = block_scope.insert_variable(ident.0, inner).expect("scope initially has no locals");
                                let (stmts, behavior) = self.lower_stmts(arm.block.stmts, block_scope);
                                scope.inherit_locals(behavior);
                                overall_behavior = Some(match overall_behavior {
                                    Some(overall) => behavior.combine_branch(overall),
                                    None => behavior
                                });

                                some_arm.get_or_insert((stmts, some_local));
                            }
                            MatchPattern::None(_) => {
                                if none_arm.is_some() {
                                    self.emit(UnreachableArm(arm.span()));
                                }

                                let (stmts, behavior) = self.lower_stmts(arm.block.stmts, scope.child_block());
                                scope.inherit_locals(behavior);
                                overall_behavior = Some(match overall_behavior {
                                    Some(overall) => overall.combine_branch(behavior),
                                    None => behavior
                                });

                                none_arm.get_or_insert(stmts);
                            }
                        }
                    }

                    if let Some(behavior) = overall_behavior {
                        scope.inherit(behavior);
                    }

                    if let (Some((some_arm, some_local)), Some(none_arm)) = (some_arm, none_arm) {
                        spark_stmts.push(Stmt::Match { expr, some_local, some_arm, none_arm });
                    } else {
                        self.emit(NonExhaustiveMatch(span));
                    }
                }
                PStmt::WhileStmt(WhileStmt { condition, block, .. }) => {
                    let cond_span = condition.span();
                    let cond = self.lower_expr(condition, &mut scope);
                    if !cond.ty.is_applicable(self.tcx.native(&BOOL_NATIVE)) {
                        self.emit(TypeMismatch {
                            expected: self.tcx.native(&BOOL_NATIVE),
                            got: cond.ty,
                            span: cond_span,
                        });
                    }

                    // don't check to see if the child scope diverges since it's not guaranteed the
                    // condition is met in the first place
                    let (stmts, behavior) = self.lower_stmts(block.stmts, scope.child_loop());
                    scope.inherit_locals(behavior);
                    spark_stmts.push(Stmt::While { cond, stmts });
                }
                PStmt::ValDeclaration(ValDeclaration { ident, r#type, init, .. }) => {
                    let init_span = init.span();
                    let init = self.lower_expr(init, &mut scope);
                    let ty = r#type
                        .map(|(_, ty)| {
                            let ty = self.sink.emit_or(LanternType::resolve(&ty, &scope, &self.tcx), self.tcx.error());
                            if !init.ty.is_applicable(ty) {
                                self.emit(TypeMismatch {
                                    expected: ty,
                                    got: init.ty,
                                    span: init_span,
                                });
                            }
                            ty
                        })
                        .unwrap_or(init.ty);
                    match scope.insert_variable(ident.0, ty) {
                        Some(index) => spark_stmts.push(Stmt::Val(index, init)),
                        None => self.emit(LocalAlreadyDeclared(ident)),
                    }
                }
                PStmt::Return(ReturnStmt { ret, expr, .. }) => {
                    let span = expr.as_ref()
                        .map(|expr| expr.span())
                        .unwrap_or(ret.span());
                    let expr = expr
                        .map(|expr| self.lower_expr(expr, &mut scope))
                        .unwrap_or(Expr::none(&self.tcx, ret.span()));

                    if !expr.ty.is_applicable(scope.expected_ret) {
                        self.emit(TypeMismatch {
                            expected: scope.expected_ret,
                            got: expr.ty,
                            span,
                        });
                    }

                    scope.diverges = true;
                    spark_stmts.push(Stmt::Return(Some(expr)));
                }
                PStmt::Pass(PassStmt { pass, expr, .. }) => {
                    let span = expr.as_ref()
                        .map(|expr| expr.span())
                        .unwrap_or(pass.span());
                    let expr = expr
                        .map(|expr| self.lower_expr(expr, &mut scope))
                        .unwrap_or(Expr::new(ExprKind::Literal(Literal::None), self.tcx.none(), pass.span()));

                    if let ScopeKind::Block { in_expr, pass, .. } = scope.kind_mut() && *in_expr {
                        if let Some(ty) = pass.ty() && !expr.ty.is_applicable(ty) {
                            self.emit(TypeMismatch {
                                expected: ty,
                                got: expr.ty,
                                span,
                            });
                        }
                        *pass = pass.upgrade(expr.ty);
                        spark_stmts.push(Stmt::Pass(expr));
                    } else {
                        self.emit(PassOutsideBlock(pass));
                    }
                }
                PStmt::Continue(cont, _) if scope.in_loop() => {
                    scope.diverges = true;
                    spark_stmts.push(Stmt::Continue(cont.span()));
                }
                PStmt::Continue(cont, _) => self.emit(ContinueOutsideLoop(cont)),
                PStmt::Break(r#break, _) if scope.in_loop() => {
                    scope.diverges = true;
                    spark_stmts.push(Stmt::Break(r#break.span()));
                }
                PStmt::Break(r#break, _) => self.emit(BreakOutsideLoop(r#break)),
                PStmt::Throw(_, expr, _) => {
                    let expr_span = expr.span();
                    let expr = self.lower_expr(expr, &mut scope);
                    if !expr.ty.is_applicable(self.tcx.native(&STR_NATIVE)) {
                        self.emit(TypeMismatch {
                            expected: self.tcx.native(&STR_NATIVE),
                            got: expr.ty,
                            span: expr_span,
                        });
                    }
                    scope.diverges = true;
                    spark_stmts.push(Stmt::Throw(expr));
                }
                PStmt::Expr(expr, _) => spark_stmts.push(Stmt::Expr(self.lower_expr(expr, &mut scope))),
            }
        }

        match scope.kind() {
            ScopeKind::Function(_, span) if !scope.diverges => {
                if !self.tcx.none().is_applicable(scope.expected_ret) {
                    self.emit(TypeMismatch {
                        expected: scope.expected_ret,
                        got: self.tcx.none(),
                        span: *span,
                    });
                }
                spark_stmts.push(Stmt::Return(None));
            }
            ScopeKind::Module(_) => spark_stmts.push(Stmt::Return(None)),
            _ => {}
        }

        (spark_stmts, scope.into_behavior())
    }

    pub fn lower_expr(&mut self, expr: PExpr, scope: &mut Scope<'_, 't>) -> Expr<'t> {
        match expr {
            PExpr::Literal(lex::Literal::None(span)) => {
                Expr::none(&self.tcx, span)
            }
            PExpr::Literal(lex::Literal::Integer(int, span)) => {
                Expr::new(ExprKind::Literal(Literal::Int(int)), self.tcx.native(&INT_NATIVE), span)
            }
            PExpr::Literal(lex::Literal::Float(float, span)) => {
                Expr::new(ExprKind::Literal(Literal::Float(float)), self.tcx.native(&FLOAT_NATIVE), span)
            }
            PExpr::Literal(lex::Literal::True(span)) => {
                Expr::new(ExprKind::Literal(Literal::True), self.tcx.native(&BOOL_NATIVE), span)
            }
            PExpr::Literal(lex::Literal::False(span)) => {
                Expr::new(ExprKind::Literal(Literal::False), self.tcx.native(&BOOL_NATIVE), span)
            }
            PExpr::Literal(lex::Literal::String(str, span)) => {
                let global = self.globals.vars.insert_str(&str);
                Expr::new(ExprKind::Global(global), self.tcx.native(&STR_NATIVE), span)
            }
            PExpr::Identifier(ident) => {
                if let Some(var) = scope.variable(ident.0) {
                    Expr::new(ExprKind::Local(var.index), var.ty, ident.span())
                } else if let Some(fun) = scope.function(ident.0) {
                    Expr::new(ExprKind::Static(fun.index), fun.ty, ident.span())
                } else {
                    self.emit(UnknownIdent { ident });
                    Expr::error(&self.tcx, ident.span())
                }
            }
            PExpr::Field(ExprField { expr, ident }) => {
                // Struct.static_function
                if let Some(ty) = self.item_static(&expr, scope) {
                    let Some(associated) = scope.associated(ty, ident.0) else {
                        self.emit(UnknownAssociated { ident, ty });
                        return Expr::error(&self.tcx, ident.span());
                    };
                    return Expr::new(ExprKind::Static(associated.index), associated.ty, ident.span());
                }

                let base = self.lower_expr(*expr, scope);
                if *base.ty == LanternType::Error {
                    return Expr::error(&self.tcx, ident.span());
                }
                match *base.ty {
                    LanternType::Struct(ref r#struct) => {
                        if let Some(LanternStructField { vis, offset, ty, .. }) = r#struct.find_field(ident.0) {
                            if !vis.is_public() && !self.source_map.is_parent(r#struct.source, scope.source) {
                                self.emit(PrivateField(ident));
                            }
                            return Expr::new(ExprKind::Field(Box::new(base), offset), ty, ident.span())
                        }
                    }
                    LanternType::Array(_) if self.symbol_table.resolve(ident.0) == "len" => {
                        return Expr::new(ExprKind::Len(Box::new(base)), self.tcx.native(&INT_NATIVE), ident.span())
                    }
                    _ if base.ty.is_native(&STR_NATIVE) && self.symbol_table.resolve(ident.0) == "len" => {
                        return Expr::new(ExprKind::Len(Box::new(base)), self.tcx.native(&INT_NATIVE), ident.span())
                    }
                    _ => {}
                }

                if scope.associated(base.ty, ident.0).is_some() {
                    self.emit(MethodAsValue(ident));
                } else {
                    self.emit(UnknownField { ident, ty: base.ty });
                }
                Expr::error(&self.tcx, ident.span())
            }
            PExpr::FunCall(ExprFunCall { expr, args, closed_paren, .. }) => {
                let span = expr.span();
                let fun = self.lower_expr(*expr, scope);

                match &*fun.ty {
                    LanternType::Function { args: fun_args, ret } => {
                        let arg_exprs = self.check_fun(args, fun_args, span, scope);
                        let ret = *ret;
                        Expr::new(ExprKind::Call(Box::new(fun), arg_exprs), ret, closed_paren.span())
                    }
                    LanternType::Error => {
                        // still typecheck the args
                        for arg in args {
                            self.lower_expr(arg, scope);
                        }
                        Expr::error(&self.tcx, closed_paren.span())
                    }
                    _ => {
                        self.emit(ExpectedFunction(span));
                        Expr::error(&self.tcx, closed_paren.span())
                    }
                }
            }
            PExpr::MethodCall(ExprMethodCall { expr, ident, args, closed_paren, .. }) => {
                let (fun, recv) = match self.item_static(&expr, scope) {
                    Some(ty) => {
                        let Some(associated) = scope.associated(ty, ident.0) else {
                            self.emit(UnknownAssociated { ident, ty });
                            for arg in args {
                                self.lower_expr(arg, scope);
                            }
                            return Expr::error(&self.tcx, ident.span());
                        };
                        (associated, None)
                    }
                    None => {
                        let recv = self.lower_expr(*expr, scope);
                        if *recv.ty == LanternType::Error {
                            // still typecheck the args
                            for arg in args {
                                self.lower_expr(arg, scope);
                            }
                            return Expr::error(&self.tcx, closed_paren.span());
                        }

                        let Some(method) = scope.associated(recv.ty, ident.0) else {
                            // TODO: diagnostic hint for (obj.field)()
                            self.emit(UnknownAssociated { ident, ty: recv.ty });
                            for arg in args {
                                self.lower_expr(arg, scope);
                            }
                            return Expr::error(&self.tcx, closed_paren.span());
                        };

                        if !method.has_receiver(recv.ty) {
                            self.emit(MissingReceiver { fun: ident });
                            // still typecheck the args
                            for arg in args {
                                self.lower_expr(arg, scope);
                            }
                            return Expr::error(&self.tcx, closed_paren.span());
                        }

                        (method, Some(recv))
                    }
                };

                let fun_index = fun.index;
                let fun_ret = fun.ret;
                if let Some(recv) = recv {
                    // skip the receiver arg
                    let method_args = fun.args.iter()
                        .skip(1)
                        .map(|(_, ty)| *ty)
                        .collect::<Vec<_>>();
                    let arg_exprs = self.check_fun(args, &method_args, ident.span(), scope);
                    Expr::new(ExprKind::CallMethod(Box::new(recv), fun_index, arg_exprs), fun_ret, closed_paren.span())
                } else {
                    let fun_ty = fun.ty;
                    let fun_args = fun.args.iter()
                        .map(|(_, ty)| *ty)
                        .collect::<Vec<_>>();
                    let arg_exprs = self.check_fun(args, &fun_args, ident.span(), scope);
                    let fun_expr = Expr::new(ExprKind::Static(fun_index), fun_ty, ident.span());
                    Expr::new(ExprKind::Call(Box::new(fun_expr), arg_exprs), fun_ret, closed_paren.span())
                }
            }
            PExpr::Struct(ExprStruct { ident, fields, closed_brace, .. }) => {
                let Some(item) = scope.item(ident.0) else {
                    self.emit(UnknownIdent { ident });
                    return Expr::error(&self.tcx, closed_brace.span());
                };
                let LanternType::Struct(ref r#struct) = *item else {
                    self.emit(NotAStruct { ty: item, span: ident.span() });
                    return Expr::error(&self.tcx, closed_brace.span());
                };

                let mut init_fields = Vec::new();
                let mut field_exprs = Vec::new();
                for field in fields {
                    match r#struct.find_field(field.ident.0) {
                        Some(struct_field) => {
                            let span = field.expr.span();
                            let field_expr = self.lower_expr(field.expr, scope);
                            if !field_expr.ty.is_applicable(struct_field.ty) {
                                self.emit(TypeMismatch {
                                    expected: struct_field.ty,
                                    got: field_expr.ty,
                                    span,
                                });
                            }
                            if init_fields.contains(&field.ident.0) {
                                self.emit(DuplicateStructField(field.ident));
                            } else {
                                init_fields.push(field.ident.0);
                                field_exprs.push((field_expr, struct_field.offset));
                            }
                        }
                        None => {
                            self.lower_expr(field.expr, scope);
                            self.emit(UnknownField { ident: field.ident, ty: item });
                        },
                    }
                }

                let struct_fields = r#struct.data().fields();
                if init_fields.len() != struct_fields.len() {
                    struct_fields.iter()
                        .filter(|field| !init_fields.contains(&field.name))
                        .for_each(|field| self.emit(MissingField { field: field.name, span: ident.span() }));
                }

                Expr::new(ExprKind::Struct(r#struct.id, field_exprs, ident.span()), item, closed_brace.span())
            }
            PExpr::Paren(ExprParen { expr, .. }) => self.lower_expr(*expr, scope),
            PExpr::Block(block) => {
                let span = block.span();
                let (stmts, behavior) = self.lower_stmts(block.stmts, scope.child_block_expr());
                if let PassBehavior::KnownType(ty) = behavior.pass && !self.tcx.none().is_applicable(ty) {
                    self.emit(TypeMismatch {
                        expected: ty,
                        got: self.tcx.none(),
                        span: block.closed_brace.span(),
                    })
                }
                scope.inherit(behavior.strip_pass());
                Expr::new(ExprKind::Block(stmts), behavior.pass.ty().unwrap_or(self.tcx.none()), span)
            }
            PExpr::Array(ExprArray { open_bracket, elements, closed_bracket, ty }) => {
                let mut ty = ty.map(|ty| self.sink.emit_or(LanternType::resolve(&ty, scope, &self.tcx), self.tcx.error()));

                let mut element_exprs = Vec::new();
                for element in elements {
                    let span = element.span();
                    let element_expr = self.lower_expr(element, scope);
                    let ty = *ty.get_or_insert(element_expr.ty);
                    if !element_expr.ty.is_applicable(ty) {
                        self.emit(TypeMismatch {
                            expected: ty,
                            got: element_expr.ty,
                            span,
                        });
                    }
                    element_exprs.push(element_expr);
                }

                match ty {
                    Some(ty) if *ty == LanternType::Error => Expr::error(&self.tcx, closed_bracket.span()),
                    Some(ty) if ty.needs_tag() => {
                        error!(in self.sink; open_bracket.span().containing(closed_bracket.span()) => "optional primitives are currently not supported as array elements");
                        Expr::error(&self.tcx, closed_bracket.span())
                    }
                    Some(ty) => Expr::new(ExprKind::Array(ty, element_exprs), self.tcx.intern(LanternType::Array(ty)), closed_bracket.span()),
                    None => {
                        self.emit(TypeRequiredForEmptyArray(open_bracket.span().containing(closed_bracket.span())));
                        Expr::error(&self.tcx, closed_bracket.span())
                    }
                }
            }
            PExpr::Index(ExprIndex { expr, index, closed_bracket, .. }) => {
                let expr_span = expr.span();
                let base = self.lower_expr(*expr, scope);

                let inner = match *base.ty {
                    LanternType::Array(inner) => inner,
                    LanternType::Error => self.tcx.error(),
                    _ if base.ty.is_native(&STR_NATIVE) => self.tcx.native(&BYTE_NATIVE),
                    _ => {
                        self.emit(CannotIndex { ty: base.ty, span: expr_span });
                        self.tcx.error()
                    }
                };

                let index_span = index.span();
                let index = self.lower_expr(*index, scope);
                if !index.ty.is_applicable(self.tcx.native(&INT_NATIVE)) {
                    self.emit(TypeMismatch {
                        expected: self.tcx.native(&INT_NATIVE),
                        got: index.ty,
                        span: index_span,
                    });
                }

                Expr::new(ExprKind::Index(Box::new(base), Box::new(index)), inner, closed_bracket.span())
            }
            PExpr::Lambda(ExprLambda { params_begin, params, ret, block, .. }) => {
                let ret = ret
                    .map(|(_, ret)| self.sink.emit_or(LanternType::resolve(&ret, scope, &self.tcx), self.tcx.error()))
                    .unwrap_or(self.tcx.none());

                let mut param_types = Vec::with_capacity(params.len());
                let mut fun_scope = scope.child_function(block.closed_brace.span(), ret);
                for param in params {
                    let ty = self.sink.emit_or(LanternType::resolve(&param.ty, scope, &self.tcx), self.tcx.error());
                    param_types.push(ty);
                    if fun_scope.insert_variable(param.ident.0, ty).is_none() {
                        self.emit(DuplicateFunArg(param.ident));
                    }
                }
                let fun_type = self.tcx.intern(LanternType::Function { args: param_types, ret });

                let (stmts, behavior) = self.lower_stmts(block.stmts, fun_scope);
                let mut module = self.source_map.get_source(scope.source).0.clone();
                module.set_extension("");
                let fun = SparkFunction::Lantern {
                    module,
                    name: format!("<anonymous>:{}", params_begin.span().start().line),
                    stmts,
                    locals: behavior.locals_used,
                };
                let fun_index = self.globals.funs.len();
                self.globals.funs.push(fun);

                Expr::new(ExprKind::Static(fun_index), fun_type, block.closed_brace.span())
            }
            PExpr::Binary(ExprBinary { lhs, op, rhs }) => {
                let lhs_span = lhs.span();
                let rhs_span = rhs.span();
                let lhs = self.lower_expr(*lhs, scope);
                let rhs = self.lower_expr(*rhs, scope);

                // special cases
                match op {
                    BinaryOperator::And(_) | BinaryOperator::Or(_) => {
                        if !lhs.ty.is_native(&BOOL_NATIVE) || !rhs.ty.is_native(&BOOL_NATIVE) {
                            self.emit(NoBinOp {
                                lhs: lhs.ty,
                                op,
                                rhs: rhs.ty,
                            });
                        }

                        let logical = match op {
                            BinaryOperator::And(_) => LogicalOperation::And,
                            BinaryOperator::Or(_) => LogicalOperation::Or,
                            _ => unreachable!(),
                        };
                        return Expr::new(
                            ExprKind::Logical(Box::new(lhs), logical, Box::new(rhs)),
                            self.tcx.native(&BOOL_NATIVE),
                            rhs_span
                        );
                    }
                    BinaryOperator::Assign(_) => {
                        if !lhs.kind.is_place() {
                            self.emit(BadAssignment(lhs_span));
                        }
                        if !rhs.ty.is_applicable(lhs.ty) {
                            self.emit(TypeMismatch {
                                expected: lhs.ty,
                                got: rhs.ty,
                                span: rhs_span,
                            });
                        }
                        return Expr::new(ExprKind::Assign(Box::new(lhs), Box::new(rhs)), self.tcx.none(), rhs_span);
                    }
                    BinaryOperator::AddAssign(_)
                    | BinaryOperator::SubAssign(_)
                    | BinaryOperator::MultAssign(_)
                    | BinaryOperator::DivAssign(_)
                    | BinaryOperator::ModAssign(_) => {
                        if !lhs.kind.is_place() {
                            self.emit(BadAssignment(lhs_span));
                        }
                        match (&*lhs.ty, &*rhs.ty) {
                            (LanternType::Native(lhs_primitive), LanternType::Native(_))
                                if let Some(op) = lhs_primitive.ops.get_bin_op(op) =>
                            {
                                return Expr::new(ExprKind::BinaryAssign(Box::new(lhs), op, Box::new(rhs)), self.tcx.none(), rhs_span);
                            }
                            _ => {
                                self.emit(NoBinOp {
                                    lhs: lhs.ty,
                                    op,
                                    rhs: rhs.ty,
                                });
                                return Expr::error(&self.tcx, rhs_span);
                            }
                        }
                    }
                    _ => {}
                }

                if *lhs.ty == LanternType::Error || *rhs.ty == LanternType::Error {
                    return Expr::error(&self.tcx, rhs_span);
                }
                if lhs.ty != rhs.ty {
                    self.emit(TypeMismatch {
                        expected: lhs.ty,
                        got: rhs.ty,
                        span: rhs_span,
                    });
                    return Expr::error(&self.tcx, rhs_span);
                }
                match (&*lhs.ty, &*rhs.ty) {
                    (LanternType::Native(lhs_primitive), LanternType::Native(_))
                        if op.is_comparison() && let Some(op) = lhs_primitive.ops.get_bin_op(op) =>
                    {
                        Expr::new(ExprKind::Binary(Box::new(lhs), op, Box::new(rhs)), self.tcx.native(&BOOL_NATIVE), rhs_span)
                    }
                    (LanternType::Native(lhs_primitive), LanternType::Native(_))
                        if let Some(op) = lhs_primitive.ops.get_bin_op(op) =>
                    {
                        let ty = lhs.ty;
                        Expr::new(ExprKind::Binary(Box::new(lhs), op, Box::new(rhs)), ty, rhs_span)
                    }
                    _ => {
                        self.emit(NoBinOp {
                            lhs: lhs.ty,
                            op,
                            rhs: rhs.ty,
                        });
                        Expr::error(&self.tcx, rhs_span)
                    }
                }
            }
            PExpr::Unary(ExprUnary { op, expr }) => {
                let span = expr.span();
                let base = self.lower_expr(*expr, scope);
                match &*base.ty {
                    LanternType::Native(primitive) if let Some(op) = primitive.ops.get_un_op(op) => {
                        let ty = base.ty;
                        Expr::new(ExprKind::Unary(op, Box::new(base)), ty, span)
                    }
                    _ => {
                        self.emit(NoUnOp {
                            ty: base.ty,
                            op,
                        });
                        Expr::error(&self.tcx, span)
                    }
                }
            }
        }
    }

    fn resolve_types(&mut self, items: &mut Vec<Item>, scope: &mut Scope<'_, 't>) -> TypeExports<'t> {
        let mut types = HashMap::new();

        // use retain to delete duplicate items
        items.retain(|item| {
            match item {
                Item::Struct(ItemStruct { vis, annotations, ident, .. }) => {
                    let r#struct = LanternStruct::new(scope.source, ident.0, self.globals.types.len());

                    for annotation in &annotations.annotations {
                        if self.symbol_table.resolve(annotation.ident.0) == "std" {
                            if let Some(args) = &annotation.args && args.args.len() == 1 {
                                self.emit(UnknownStdType(args.args[0]));
                            } else {
                                self.emit(AnnotationArgMismatch {
                                    expected: 1,
                                    got: annotation.args.as_ref().map_or_default(|args| args.args.len()),
                                    span: ident.span(),
                                });
                            }
                        } else {
                            self.emit(UnknownAnnotation(annotation.ident));
                        }
                    }

                    if scope.is_duplicate_item(ident.0) {
                        self.emit(StructAlreadyDeclared(ident.0, ident.span()));
                        return false;
                    }

                    let ty = self.tcx.intern(LanternType::Struct(r#struct));
                    scope.insert_item(ident.0, ty);
                    if vis.is_public() {
                        types.insert(ident.0, ty);
                    }

                    let LanternType::Struct(r#struct) = ty.as_ty() else { unreachable!() };
                    self.globals.types.push(&r#struct.data);
                    true
                }
                Item::NativeType(ItemNativeType { vis, ident, .. }) => {
                    if let Some(primitive) = native::get_native(self.symbol_table.resolve(ident.0)) {
                        let ty = self.tcx.native(primitive);
                        if scope.insert_item(ident.0, ty).is_none() {
                            self.emit(PrimitiveAlreadyDeclared(*ident));
                            return false;
                        }
                        if vis.is_public() {
                            types.insert(ident.0, ty);
                        }
                        true
                    } else {
                        self.emit(UnknownPrimitive(*ident));
                        false
                    }
                }
                _ => true,
            }
        });

        TypeExports { types }
    }

    fn build_types_and_funs(
        &mut self,
        items: Vec<Item>,
        scope: &mut Scope<'_, 't>,
    ) -> (Vec<PendingBody<'t>>, FunctionExports<'t>) {
        let mut fun_exports = HashMap::new();
        // this is ok since TypeId only hashes an address to a LanternType
        #[allow(clippy::mutable_key_type)]
        let mut associated: HashMap<_, HashMap<_, _>> = HashMap::new();
        let funs = items.into_iter().filter_map(|item| match item {
            Item::Fun(item_fun) => {
                let sig = &item_fun.sig;
                let args = sig.args.iter()
                    .map(|FunArg { ident, r#type, .. }| {
                        (ident.0, self.sink.emit_or(LanternType::resolve(r#type, scope, &self.tcx), self.tcx.error()))
                    })
                    .collect();

                let ret = sig.ret.as_ref()
                    .map(|(_, ty)| self.sink.emit_or(LanternType::resolve(ty, scope, &self.tcx), self.tcx.error()))
                    .unwrap_or(self.tcx.none());

                let fun = LanternFunction::new(self.globals.funs.len(), args, ret, &self.tcx);
                match &sig.name.base {
                    Some(ty) => {
                        match LanternType::resolve(ty, scope, &self.tcx) {
                            Ok(ty) => {
                                if scope.insert_associated(ty, sig.name.ident.0, fun.clone()).is_none() {
                                    self.emit(FunAlreadyDeclared(sig.name.clone()));
                                    return None;
                                }
                                if item_fun.vis.is_public() {
                                    associated.entry(ty).or_default().insert(sig.name.ident.0, fun.clone());
                                }
                            }
                            Err(err) => {
                                self.sink.emit(err);
                                return None;
                            }
                        }
                    }
                    None => {
                        if scope.insert_function(sig.name.ident.0, fun.clone()).is_none() {
                            self.emit(FunAlreadyDeclared(sig.name.clone()));
                            return None;
                        }
                        if item_fun.vis.is_public() {
                            fun_exports.insert(sig.name.ident.0, fun.clone());
                        }
                        if scope.is_root() && self.symbol_table.resolve(sig.name.ident.0) == ENTRYPOINT_NAME {
                            match &mut self.globals.entrypoint {
                                Some(_) => self.emit(EntrypointAlreadyDefined(sig.name.span())),
                                entrypoint => {
                                    *entrypoint = Some(fun.index);
                                    if !sig.args.is_empty() {
                                        self.emit(InvalidEntrypointArguments(sig.span()));
                                    }
                                    if ret != self.tcx.none() {
                                        self.emit(InvalidEntrypointReturn(sig.span()));
                                    }
                                }
                            }
                        }
                    }
                }
                // this gets overridden when the function is lowered
                self.globals.funs.push(SparkFunction::Lantern {
                    module: PathBuf::new(),
                    name: String::new(),
                    stmts: Vec::new(),
                    locals: 0,
                });
                Some(PendingBody::new(fun, item_fun))
            }
            Item::NativeFun(ItemNativeFun { vis, sig: FunSig { name, open_paren, args, closed_paren, ret }, semi, .. }) => {
                let base = name.base.as_ref()
                    .map(|ty| self.sink.emit_or(LanternType::resolve(ty, scope, &self.tcx), self.tcx.error()));

                let mut arg_types = Vec::new();
                let mut has_err = false;
                for arg in &args {
                    match LanternType::resolve(&arg.r#type, scope, &self.tcx) {
                        Ok(ty) => arg_types.push(ty),
                        Err(err) => {
                            self.sink.emit(err);
                            has_err = true;
                        }
                    }
                }

                let ret_ty = ret.as_ref()
                    .map(|(_, ty)| self.sink.emit_or(LanternType::resolve(ty, scope, &self.tcx), self.tcx.error()))
                    .unwrap_or(self.tcx.none());

                if has_err || *ret_ty == LanternType::Error || base.is_some_and(|ty| *ty == LanternType::Error) {
                    return None;
                }

                let fun_name = name.ident.0;
                let args = args.iter().zip(arg_types.iter())
                    .map(|(arg, ty)| (arg.ident.0, *ty))
                    .collect();
                let fun = LanternFunction::new(self.globals.funs.len(), args, ret_ty, &self.tcx);

                let native = match NativeFun::from_def(base, self.symbol_table.resolve(fun_name), &arg_types, ret_ty, &self.tcx) {
                    Ok(native) => Some(native),
                    Err(FromDefError::NotFound) => {
                        self.emit(UnknownNative(name.clone()));
                        None
                    }
                    Err(FromDefError::MismatchedArgs) => {
                        self.emit(MismatchedNativeArgs(open_paren.span().containing(closed_paren.span())));
                        None
                    }
                    Err(FromDefError::MismatchedRet) => {
                        let span = ret.as_ref().map_or(semi.span(), |(_, ty)| ty.span());
                        self.emit(MismatchedNativeRet(span));
                        None
                    }
                };

                match base {
                    Some(base) => {
                        if scope.insert_associated(base, fun_name, fun.clone()).is_none() {
                            self.emit(NativeAlreadyDeclared(name.clone()));
                            return None;
                        }
                        if vis.is_public() {
                            associated.entry(base).or_default().insert(fun_name, fun);
                        }
                    }
                    None => {
                        if scope.insert_function(fun_name, fun.clone()).is_none() {
                            self.emit(NativeAlreadyDeclared(name.clone()));
                            return None;
                        }
                        if vis.is_public() {
                            fun_exports.insert(fun_name, fun);
                        }
                    }
                }
                let name = name.display(self.symbol_table);
                let mut module = self.source_map.get_source(scope.source).0.clone();
                module.set_extension("");
                if let Some(native) = native {
                    self.globals.funs.push(SparkFunction::Native {
                        module,
                        name,
                        native,
                    });
                } else {
                    // "dummy" function
                    self.globals.funs.push(SparkFunction::Lantern {
                        module,
                        name,
                        stmts: Vec::new(),
                        locals: 0,
                    });
                }
                None
            }
            Item::Struct(ItemStruct { ident, fields, .. }) => {
                let fields = fields.iter()
                    .map(|StructField { vis, ident, r#type, .. }| {
                        // type may not have fields initialized, but structs have constant
                        // size/alignment and primitives are hardcoded
                        let ty = self.sink.emit_or(LanternType::resolve(r#type, scope, &self.tcx), self.tcx.error());
                        if ty.needs_tag() {
                            error!(in self.sink; r#type.span() => "optional primitives are currently not supported as struct fields");
                        }
                        (*vis, ident.0, ty)
                    })
                .collect();

                let item = scope.item(ident.0).expect("types were resolved");
                let LanternType::Struct(ref r#struct) = *item else { panic!("resolved type not a struct") };
                // self.globals.types holds a reference to the OnceCell
                r#struct.init(fields);
                None
            }
            _ => None,
        }).collect();

        (funs, FunctionExports { funs: fun_exports, associated })
    }

    fn lower_fun_bodies(&mut self, funs: Vec<PendingBody<'t>>, scope: &Scope<'_, 't>) {
        for PendingBody { fun, def: ItemFun { sig, block, .. } } in funs {
            let mut fun_scope = scope.child_function(block.closed_brace.span(), fun.ret);
            fun.args.iter().zip(sig.args).for_each(|((arg_name, ty), fun_arg)| {
                if fun_scope.insert_variable(*arg_name, *ty).is_none() {
                    self.emit(DuplicateFunArg(fun_arg.ident));
                }
            });
            let (stmts, behavior) = self.lower_stmts(block.stmts, fun_scope);
            let mut module = self.source_map.get_source(scope.source).0.clone();
            module.set_extension("");
            self.globals.funs[fun.index] = SparkFunction::Lantern {
                module,
                name: sig.name.display(self.symbol_table),
                stmts,
                locals: behavior.locals_used,
            };
        }
    }

    fn check_if(&mut self, if_stmt: parse::IfStmt, scope: &mut Scope<'_, 't>) -> IfStmt<'t> {
        let (if_stmt, behavior) = self.check_if_stmt(if_stmt, scope);
        scope.inherit(behavior);
        if_stmt
    }

    fn check_if_stmt(
        &mut self,
        parse::IfStmt { condition, block, branch, ..}: parse::IfStmt,
        scope: &mut Scope<'_, 't>,
    ) -> (IfStmt<'t>, ScopeBehavior<'t>) {
        let condition_span = condition.span();
        let cond = self.lower_expr(condition, scope);
        if !cond.ty.is_applicable(self.tcx.native(&BOOL_NATIVE)) {
            self.emit(TypeMismatch {
                expected: self.tcx.native(&BOOL_NATIVE),
                got: cond.ty,
                span: condition_span,
            });
        }

        let (stmts, block_behavior) = self.lower_stmts(block.stmts, scope.child_block());
        scope.inherit_locals(block_behavior);

        let (branch, rest_behavior) = match branch {
            Some((_, branch)) => match *branch {
                parse::IfBranch::ElseIf(if_stmt) => {
                    let (if_stmt, behavior) = self.check_if_stmt(*if_stmt, scope);
                    (Some(IfBranch::ElseIf(Box::new(if_stmt))), behavior)
                }
                parse::IfBranch::Else(block) => {
                    let (stmts, behavior) = self.lower_stmts(block.stmts, scope.child_block());
                    (Some(IfBranch::Else(stmts)), behavior)
                }
            }
            // without an `else` the chain can always fall through
            None => (None, block_behavior.guaranteed_converges()),
        };

        (IfStmt { cond, stmts, branch }, block_behavior.combine_branch(rest_behavior))
    }

    fn check_fun(&mut self, args: Vec<PExpr>, fun_args: &[TypeId<'t>], span: Span, scope: &mut Scope<'_, 't>) -> Vec<Expr<'t>> {
        if fun_args.len() != args.len() {
            self.emit(FunctionArgMismatch {
                expected: fun_args.len(),
                got: args.len(),
                span,
            });
        }

        let mut fun_args_iter = fun_args.iter();
        let mut arg_exprs = Vec::new();
        for arg in args {
            let span = arg.span();
            let arg_expr = self.lower_expr(arg, scope);
            if let Some(fun_arg) = fun_args_iter.next() && !arg_expr.ty.is_applicable(*fun_arg) {
                self.emit(TypeMismatch {
                    expected: *fun_arg,
                    got: arg_expr.ty,
                    span,
                });
            }
            arg_exprs.push(arg_expr);
        }
        arg_exprs
    }

    fn item_static(&self, expr: &PExpr, scope: &Scope<'_, 't>) -> Option<TypeId<'t>> {
        match expr {
            PExpr::Identifier(ident) if let Some(item) = scope.item(ident.0) && scope.variable(ident.0).is_none() => Some(item),
            _ => None,
        }
    }

    fn emit(&mut self, diag: impl DiagnosticError) {
        self.sink.emit(diag.into_diagnostic(self.symbol_table));
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum SparkFunction<'t> {
    Lantern {
        module: PathBuf,
        name: String,
        stmts: Vec<Stmt<'t>>,
        locals: usize,
    },
    Native {
        module: PathBuf,
        name: String,
        native: NativeFun,
    },
}

