//! Emits the canonical typed text IR (`grir`) of a compiled grug file.
//!
//! The format is a line-oriented, three-address text form of the [typed
//! AST](crate::ast). It carries every resolved type, the name of every host
//! function and a source position per instruction, so a host can translate it
//! to another instruction set (grug-for-minecraft turns it into Java bytecode)
//! without a second frontend.
//!
//! The shape of one file is:
//!
//! ```text
//! t1: number = 25
//! member x: number = t1
//!
//! export on_tick()
//!     t1: bool = gt x t2 @4:8
//!     ...
//!
//! helper foo(n: number) number
//!     ...
//! ```
//!
//! Members come first, then the on functions in the order `mod_api.json`
//! declares them, then the helpers in source order. A temporary counter starts
//! at `t1` for every function and for the member block, so a name is never
//! reused across functions. Instructions are indented four spaces inside a
//! function, labels stay in the first column, and one blank line separates two
//! blocks. A call writes only the callee's name and its arguments, since a
//! local function's name always starts with `_` and a host function's never
//! does; `host` and `helper` are keywords of a definition, not of a call. A
//! call whose value is discarded is that name and its arguments alone, and one
//! that keeps its value also has the `t<number>: <type> =` prefix, which is the
//! only thing that tells them apart because there is no call keyword.
//!
//! A type annotation is one of `number`, `bool`, `string`, `id` and `void`,
//! which are the runtime's storage classes rather than the names the source
//! gave them: a class or a generic instance is an `id`, because the runtime
//! holds it in the same slot as a custom id, and a resource or an entity
//! string is a `string`, because the bytecode loads all three string kinds
//! with one instruction. A call's generic arguments keep their full types,
//! since they select which host function runs.
//!
//! A position (` @line:column`, both 1-based, the numbers grug's own runtime
//! errors print) is written only when it differs from the previous
//! instruction's, except that the first instruction of every function always
//! carries one. Comments and empty source lines are not part of the IR.

use crate::ast::*;
use crate::error::SourceSpan;
use std::collections::HashSet;
use std::fmt::Write as _;

/// Emits the canonical text IR of one compiled grug file.
pub fn emit(ast: &GrugAst<'_>) -> String {
    let member_names: HashSet<&str> = ast.members.iter().map(|m| m.name.to_str()).collect();
    let mut emitter = Emitter {
        out: String::new(),
        file_text: ast.file_text.to_str(),
        member_names,
        indent: 0,
        temp: 1,
        label: 1,
        last_pos: None,
        force_pos: false,
        loops: Vec::new(),
        reserved: HashSet::new(),
    };

    if !ast.members.is_empty() {
        emitter.begin_block();
        emitter.temp = 1;
        emitter.label = 1;
        emitter.force_pos = true;
        emitter.reserved = emitter.member_names.iter().map(|name| (*name).to_owned()).collect();
        for member in ast.members.iter() {
            let value = emitter.expr(&member.assignment_expr, member.span);
            emitter.instr(
                &format!(
                    "member {}: {} = {}",
                    member.name.to_str(),
                    storage_class(&member.ty),
                    value
                ),
                member.span,
            );
        }
    }

    for on_function in ast.on_functions.iter().flatten() {
        emitter.begin_block();
        emitter.begin_function();
        emitter.reserve(on_function.parameters, on_function.body_statements);
        let parameters = emitter.parameters(on_function.parameters);
        emitter.line(&format!(
            "export {}({})",
            on_function.name.to_str(),
            parameters
        ));
        emitter.function_body(on_function.body_statements);
    }

    for helper in ast.helper_functions.iter() {
        emitter.begin_block();
        emitter.begin_function();
        emitter.reserve(helper.parameters, helper.body_statements);
        let parameters = emitter.parameters(helper.parameters);
        let mut header = format!("helper {}({})", helper.name.to_str(), parameters);
        if helper.return_type != Type::Void {
            write!(header, " {}", storage_class(&helper.return_type)).unwrap();
        }
        emitter.line(&header);
        emitter.function_body(helper.body_statements);
    }

    emitter.out
}

/// Inserts every name a block declares as a local, including the nested blocks' declarations.
fn reserve_locals(statements: &[Statement<'_>], reserved: &mut HashSet<String>) {
    for statement in statements {
        match statement {
            Statement::Variable {
                name, ty: Some(_), ..
            } => {
                reserved.insert(name.to_str().to_owned());
            }
            Statement::If {
                if_block,
                else_block,
                ..
            } => {
                reserve_locals(if_block, reserved);
                reserve_locals(else_block, reserved);
            }
            Statement::While { block, .. } => reserve_locals(block, reserved),
            _ => {}
        }
    }
}

struct Emitter<'a> {
    out: String,
    file_text: &'a str,
    member_names: HashSet<&'a str>,
    indent: usize,
    temp: u32,
    label: u32,
    /// The position the previous instruction printed, if any.
    last_pos: Option<(usize, usize)>,
    /// Forces the next instruction to carry a position, even if it repeats one.
    force_pos: bool,
    /// The `continue` label and then the `break` label of each enclosing loop.
    loops: Vec<(u32, u32)>,
    /// The names a temporary of the current block must not take, because the block can read
    /// them as a member, a parameter or a local.
    reserved: HashSet<String>,
}

impl<'a> Emitter<'a> {
    /// Starts a new block with one blank line between it and the previous one.
    fn begin_block(&mut self) {
        if !self.out.is_empty() {
            self.out.push('\n');
        }
    }

    /// Resets the counters that belong to a function. The header is written
    /// before the body indents.
    fn begin_function(&mut self) {
        self.indent = 0;
        self.temp = 1;
        self.label = 1;
        self.loops.clear();
        self.force_pos = true;
    }

    /// Writes a line that is not an instruction, such as a function header.
    fn line(&mut self, text: &str) {
        for _ in 0..self.indent {
            self.out.push_str("    ");
        }
        self.out.push_str(text);
        self.out.push('\n');
    }

    /// Writes one instruction, with its position when the position changed.
    fn instr(&mut self, text: &str, span: SourceSpan) {
        for _ in 0..self.indent {
            self.out.push_str("    ");
        }
        self.out.push_str(text);
        let pos = (span.line, span.get_col(self.file_text));
        if self.force_pos || self.last_pos != Some(pos) {
            write!(self.out, " @{}:{}", pos.0, pos.1).unwrap();
            self.last_pos = Some(pos);
            self.force_pos = false;
        }
        self.out.push('\n');
    }

    /// Writes a label, which stays in the first column like grug-ir's labels.
    fn emit_label(&mut self, label: u32) {
        writeln!(self.out, "L{label}:").unwrap();
    }

    /// A name no other name in the block takes, because a temporary that shares a name with a
    /// member, parameter or local cannot be told from it in the emitted text. A block with no such
    /// name sees the same `t1`, `t2`, ... it always did.
    fn new_temp(&mut self) -> String {
        loop {
            let temp = format!("t{}", self.temp);
            self.temp += 1;
            if !self.reserved.contains(temp.as_str()) {
                return temp;
            }
        }
    }

    /// Reserves every name the function can read as something other than a temporary: the file's
    /// members, its parameters and every local it declares, nested blocks included.
    fn reserve(&mut self, parameters: &[Parameter<'_>], statements: &[Statement<'_>]) {
        self.reserved = self.member_names.iter().map(|name| (*name).to_owned()).collect();
        for parameter in parameters {
            self.reserved.insert(parameter.name.to_str().to_owned());
        }
        reserve_locals(statements, &mut self.reserved);
    }

    fn new_label(&mut self) -> u32 {
        let label = self.label;
        self.label += 1;
        label
    }

    fn parameters(&self, parameters: &[Parameter<'_>]) -> String {
        parameters
            .iter()
            .map(|parameter| {
                format!(
                    "{}: {}",
                    parameter.name.to_str(),
                    storage_class(&parameter.ty)
                )
            })
            .collect::<Vec<_>>()
            .join(", ")
    }

    fn function_body(&mut self, statements: &[Statement<'_>]) {
        self.indent = 1;
        self.statements(statements);
        self.indent = 0;
    }

    /// Emits the statements of a nested block, which keeps the indentation of
    /// the block that holds it.
    fn statements(&mut self, statements: &[Statement<'_>]) {
        for statement in statements.iter() {
            self.statement(statement);
        }
    }

    /// Emits an `if` statement and writes the label its chain falls through to
    /// after the whole chain.
    ///
    /// A chain of `else if`s shares one end label, so an `else if` lowers to a
    /// branch to the next link and never to an empty block of its own. The
    /// links' labels are allocated before the end label, which keeps their
    /// numbers in the order their instructions appear.
    fn if_statement(&mut self, statement: &Statement<'_>) {
        let mut link_labels = Vec::new();
        let mut link = statement;
        loop {
            let Statement::If {
                is_chained,
                else_block,
                ..
            } = link
            else {
                unreachable!("if_statement is only reached from an if statement");
            };
            if *is_chained || !else_block.is_empty() {
                link_labels.push(self.new_label());
            } else {
                // No else part: the condition jumps straight to the end.
                link_labels.push(0);
            }
            if !*is_chained {
                break;
            }
            link = &else_block[0];
        }
        let end_label = self.new_label();

        let mut link = statement;
        let mut index = 0;
        loop {
            let Statement::If {
                condition,
                is_chained,
                if_block,
                else_block,
                ..
            } = link
            else {
                unreachable!("if_statement is only reached from an if statement");
            };
            let pos = condition.span;
            let condition = self.expr(condition, pos);
            let failure_label = match link_labels[index] {
                0 => end_label,
                label => label,
            };
            self.instr(&format!("ifnot {} goto L{}", condition, failure_label), pos);
            self.statements(if_block);
            if failure_label != end_label {
                self.instr(&format!("goto L{}", end_label), pos);
                self.emit_label(failure_label);
            }
            if !*is_chained {
                self.statements(else_block);
                break;
            }
            link = &else_block[0];
            index += 1;
        }

        self.emit_label(end_label);
    }

    fn statement(&mut self, statement: &Statement<'_>) {
        match statement {
            Statement::Variable {
                name,
                ty,
                assignment_expr,
                name_span,
                ..
            } => {
                let value = self.expr(assignment_expr, *name_span);
                match ty {
                    Some(ty) => self.instr(
                        &format!("local {}: {} = {}", name.to_str(), storage_class(ty), value),
                        *name_span,
                    ),
                    None => self.instr(&format!("{} = {}", name.to_str(), value), *name_span),
                }
            }
            Statement::Call(call) => {
                // A call statement's instructions all point at the call site,
                // so the whole statement keeps one annotation.
                let pos = match &call.data {
                    ExprData::Call { name_span, .. } => *name_span,
                    _ => call.span,
                };
                self.expr(call, pos);
            }
            Statement::If { .. } => self.if_statement(statement),
            Statement::While { condition, block } => {
                let pos = condition.span;
                let condition_label = self.new_label();
                let end_label = self.new_label();
                self.emit_label(condition_label);
                let condition = self.expr(condition, pos);
                self.instr(&format!("ifnot {} goto L{}", condition, end_label), pos);
                self.loops.push((condition_label, end_label));
                for statement in block.iter() {
                    self.statement(statement);
                }
                self.loops.pop();
                self.instr(&format!("goto L{}", condition_label), pos);
                self.emit_label(end_label);
            }
            Statement::Return { return_span, expr } => match expr {
                Some(expr) => {
                    let value = self.expr(expr, *return_span);
                    self.instr(&format!("return {}", value), *return_span);
                }
                None => self.instr("return", *return_span),
            },
            Statement::Break(span) => {
                let (_, break_label) = *self.loops.last().expect("break outside a loop");
                self.instr(&format!("goto L{}", break_label), *span);
            }
            Statement::Continue(span) => {
                let (continue_label, _) = *self.loops.last().expect("continue outside a loop");
                self.instr(&format!("goto L{}", continue_label), *span);
            }
            Statement::Comment { .. } | Statement::EmptyLine => {}
        }
    }

    /// Emits the instructions of an expression and returns the operand that
    /// holds its value. `pos` is the position of the statement that owns the
    /// expression, so every instruction of one statement shares one
    /// annotation; a call's own instruction uses the call site instead. A call
    /// that returns nothing emits the callee and its arguments alone and
    /// returns an empty string, which only a statement position can use: the
    /// missing `t<number>: <type> =` prefix is what distinguishes it from a
    /// call whose value is kept, since `.grir` has no call keyword.
    fn expr(&mut self, expr: &Expr<'_>, pos: SourceSpan) -> String {
        let ty = *expr
            .result_type
            .expect("type propagation fills result_type");
        match &expr.data {
            ExprData::True => self.value(&ty, "true", pos),
            ExprData::False => self.value(&ty, "false", pos),
            ExprData::Number(number, _) => self.value(&ty, &format!("{}", number), pos),
            ExprData::String(value) => {
                self.value(&ty, &format!("\"{}\"", escape(value.to_str())), pos)
            }
            ExprData::Resource(value) => {
                self.value(&ty, &format!("r\"{}\"", escape(value.to_str())), pos)
            }
            ExprData::Entity(value) => {
                self.value(&ty, &format!("e\"{}\"", escape(value.to_str())), pos)
            }
            ExprData::Identifier(name) => {
                let name = name.to_str();
                if self.member_names.contains(name) {
                    self.value(&ty, name, pos)
                } else {
                    name.to_string()
                }
            }
            ExprData::Unary {
                op, expr: inner, ..
            } => {
                let operand = self.expr(inner, pos);
                let operator = match op {
                    UnaryOperator::Not => "not",
                    UnaryOperator::Minus => "neg",
                };
                let temp = self.new_temp();
                self.instr(
                    &format!(
                        "{}: {} = {} {}",
                        temp,
                        storage_class(&ty),
                        operator,
                        operand
                    ),
                    pos,
                );
                temp
            }
            ExprData::Binary {
                op, left, right, ..
            } => match op {
                BinaryOperator::And => self.short_circuit(left, right, pos, true),
                BinaryOperator::Or => self.short_circuit(left, right, pos, false),
                _ => {
                    let left = self.expr(left, pos);
                    let right = self.expr(right, pos);
                    let operator = match op {
                        BinaryOperator::DoubleEquals => "eq",
                        BinaryOperator::NotEquals => "ne",
                        BinaryOperator::Greater => "gt",
                        BinaryOperator::GreaterEquals => "ge",
                        BinaryOperator::Less => "lt",
                        BinaryOperator::LessEquals => "le",
                        BinaryOperator::Plus => "add",
                        BinaryOperator::Minus => "sub",
                        BinaryOperator::Multiply => "mul",
                        BinaryOperator::Division => "div",
                        BinaryOperator::And | BinaryOperator::Or => unreachable!(),
                    };
                    let temp = self.new_temp();
                    self.instr(
                        &format!(
                            "{}: {} = {} {} {}",
                            temp,
                            storage_class(&ty),
                            operator,
                            left,
                            right
                        ),
                        pos,
                    );
                    temp
                }
            },
            ExprData::Call {
                receiver,
                name,
                args,
                ptr,
                name_span,
                generics,
            } => {
                let mut operands = Vec::with_capacity(args.len() + 1);
                if let Some(receiver) = receiver {
                    operands.push(self.expr(receiver, pos));
                }
                for argument in args.iter() {
                    operands.push(self.expr(argument, pos));
                }
                let mut callee = name.to_str().to_owned();
                if ptr.is_some() && !generics.is_empty() {
                    callee.push('[');
                    for (i, generic) in generics.iter().enumerate() {
                        if i != 0 {
                            callee.push_str(", ");
                        }
                        write!(callee, "{}", generic).unwrap();
                    }
                    callee.push(']');
                }
                let arguments = operands.join(", ");
                if ty == Type::Void {
                    self.instr(&format!("{}({})", callee, arguments), *name_span);
                    String::new()
                } else {
                    let temp = self.new_temp();
                    self.instr(
                        &format!(
                            "{}: {} = {}({})",
                            temp,
                            storage_class(&ty),
                            callee,
                            arguments
                        ),
                        *name_span,
                    );
                    temp
                }
            }
            ExprData::Parenthesized(inner) => self.expr(inner, pos),
        }
    }

    /// Emits an expression whose value is discarded, which a call statement
    /// and a member initializer both use.
    fn value(&mut self, ty: &Type<'_>, value: &str, span: SourceSpan) -> String {
        let temp = self.new_temp();
        self.instr(
            &format!("{}: {} = {}", temp, storage_class(ty), value),
            span,
        );
        temp
    }

    /// Emits `a and b` or `a or b` through labels, so the right operand, and
    /// any host function it calls, runs only when the left one does not decide
    /// the answer.
    fn short_circuit(
        &mut self,
        left: &Expr<'_>,
        right: &Expr<'_>,
        pos: SourceSpan,
        is_and: bool,
    ) -> String {
        let left = self.expr(left, pos);
        let temp = self.new_temp();
        let branch = self.new_label();
        let end = self.new_label();
        let branch_on = if is_and { "ifnot" } else { "if" };
        self.instr(&format!("{} {} goto L{}", branch_on, left, branch), pos);
        let right = self.expr(right, pos);
        self.instr(&format!("{} {} goto L{}", branch_on, right, branch), pos);
        let short_value = if is_and { "true" } else { "false" };
        self.instr(&format!("{}: bool = {}", temp, short_value), pos);
        self.instr(&format!("goto L{}", end), pos);
        self.emit_label(branch);
        let value = if is_and { "false" } else { "true" };
        self.instr(&format!("{}: bool = {}", temp, value), pos);
        self.emit_label(end);
        temp
    }
}

/// The runtime storage class of a type.
///
/// The IR is written after type checking, and the runtime stores a value in
/// one of four classes plus `void`: a float, a bool, a string and an object
/// id. So a class or generic instance annotation is an `id`, and a resource or
/// entity string annotation is a `string`, since the bytecode loads every
/// string kind with one instruction.
fn storage_class(ty: &Type<'_>) -> &'static str {
    match ty {
        Type::Void => "void",
        Type::Bool => "bool",
        Type::Number => "number",
        Type::String => "string",
        Type::Id { .. } => "id",
        Type::Resource { .. } | Type::Entity { .. } => "string",
        Type::Existential { .. } => {
            unreachable!("type propagation resolves every existential before it fills result_type")
        }
    }
}

/// Escapes a string with the escapes grug's tokenizer understands, so one
/// instruction always stays on one line.
fn escape(value: &str) -> String {
    let mut escaped = String::with_capacity(value.len());
    for c in value.chars() {
        match c {
            '\\' => escaped.push_str("\\\\"),
            '"' => escaped.push_str("\\\""),
            '\n' => escaped.push_str("\\n"),
            '\r' => escaped.push_str("\\r"),
            '\t' => escaped.push_str("\\t"),
            c => escaped.push(c),
        }
    }
    escaped
}
