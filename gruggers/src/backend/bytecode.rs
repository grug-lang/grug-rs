use allocator_api2::vec::Vec as ArenaVec;

use crate::arena::Arena;
use crate::ast::{
    BinaryOperator, Expr, ExprData, GrugAst, HelperFunction, OnFunction, Statement, Type,
    UnaryOperator,
};
use crate::backend::Backend;
use crate::error::SourceSpan;
use crate::frontend::type_propagation::TypeListDisplay;
use crate::nt;
use crate::ntstring::{NTOsStrPtr, NTStr, NTStrPtr};
use crate::shared_vec::SharedVec;
use crate::types::{ErasedHostFn, FileId, GrugEntity, Mode, Value};
use crate::xar::{ErasedPtr, ErasedXar};

use gruggers_core::export_backend;
use gruggers_core::runtime_error::{
    MAX_RECURSION_LIMIT, ON_FN_TIME_LIMIT, RuntimeError, RuntimeErrorKind, StackFrame,
};
use gruggers_core::state::State;

use std::alloc::Layout;
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::ffi::OsStr;
use std::ptr::NonNull;
use std::time::{Duration, Instant};

struct Compiler<'a> {
    globals: HashMap<&'a str, u32>,
    locals: Vec<HashMap<&'a str, u32>>,
    locals_sizes: Vec<usize>,
    current_scope_size: usize,
    locals_size_max: u32,
    helper_fn_patches: Vec<(
        /* location of call instruction */ usize,
        /* name */ &'a str,
    )>,
    while_loop_patches: Vec<(
        /* continue destination */ usize,
        Vec</* break patch locations */ usize>,
    )>,
}

impl<'a> Compiler<'a> {
    fn new() -> Self {
        Self {
            globals: HashMap::new(),
            locals: Vec::new(),
            locals_sizes: Vec::new(),
            current_scope_size: 0,
            locals_size_max: 0,
            helper_fn_patches: Vec::new(),
            while_loop_patches: Vec::new(),
        }
    }

    fn compile(ast: &GrugAst<'a>, path: &OsStr, mode: Mode) -> CompiledFile {
        let mut compiler = Compiler::new();
        let mut instructions = Instructions::new(path, ast.file_text.to_str());

        let globals_size = ast.members.len() + 1;

        instructions.insert_on_fn(
            0,
            GrugFnData {
                name: nt!("init_globals"),
                location: 0,
                args_count: 1,
                locals_size: 0,
            },
        );
        let me_location = compiler.insert_global_variable("me");
        instructions.push_ins(Op::StoreGlobal { index: me_location }, None);
        for global in ast.members.iter() {
            compiler.compile_expr(&mut instructions, &global.assignment_expr);
            let i = compiler.insert_global_variable(global.name.to_str());
            instructions.push_ins(Op::StoreGlobal { index: i }, Some(global.span));
        }
        // Note(nikhil): Maybe this should point to the location of the last member variable
        instructions.push_ins(Op::ReturnVoid, None);

        for (i, on_function) in ast.on_functions.iter().enumerate() {
            let Some(on_function) = on_function else {
                continue;
            };
            compiler.compile_on_fn(&mut instructions, on_function, i + 1);
        }

        for helper_function in ast.helper_functions.iter() {
            compiler.compile_helper_fn(&mut instructions, helper_function);
        }
        for (patch_loc, name) in compiler.helper_fn_patches {
            let data_loc = instructions
                .get_helper_fn_info(name)
                .expect("helper function exists");
            instructions
                .try_patch(Op::CallHelperFunction { data_loc }, patch_loc)
                .unwrap();
        }
        // panic!("{}", instructions);
        CompiledFile {
            instructions,
            globals_size,
            mode,
            data: ErasedXar::new(Layout::array::<Value>(globals_size).expect("invalid layout")),
        }
    }

    fn compile_helper_fn(
        &mut self,
        instructions: &mut Instructions,
        helper_function: &'a HelperFunction,
    ) {
        debug_assert_eq!(self.locals.len(), 0);
        debug_assert_eq!(self.current_scope_size, 0);
        debug_assert_eq!(self.locals_size_max, 0);
        debug_assert_eq!(self.while_loop_patches.len(), 0);
        self.push_scope();
        let begin_location = instructions.get_loc();
        for param in helper_function.parameters {
            self.insert_local_variable(param.name.to_str());
        }
        for statement in &*helper_function.body_statements {
            self.compile_statement(instructions, statement);
        }
        instructions.push_ins(Op::ReturnVoid, None);
        instructions.insert_helper_fn(
            helper_function.name.to_ntstr(),
            helper_function.parameters.len() as u32,
            self.locals_size_max,
            begin_location,
        );
        self.locals_size_max = 0;
        self.pop_scope();
    }

    fn compile_on_fn(
        &mut self,
        instructions: &mut Instructions,
        on_function: &'a OnFunction,
        index: usize,
    ) {
        debug_assert_eq!(self.locals.len(), 0);
        debug_assert_eq!(self.current_scope_size, 0);
        debug_assert_eq!(self.locals_size_max, 0);
        debug_assert_eq!(self.while_loop_patches.len(), 0);
        self.push_scope();
        let begin_location = instructions.get_loc();
        let param_count = on_function.parameters.len();
        for param in on_function.parameters {
            self.insert_local_variable(param.name.to_str());
        }
        for statement in &*on_function.body_statements {
            self.compile_statement(instructions, statement);
        }
        // TODO: Maybe we need to store the end span of the function
        instructions.push_ins(Op::ReturnVoid, None);
        instructions.insert_on_fn(
            index,
            GrugFnData {
                name: on_function.name.to_ntstr(),
                location: begin_location,
                args_count: param_count as u32,
                locals_size: self.locals_size_max,
            },
        );
        self.locals_size_max = 0;
        self.pop_scope();
    }

    fn compile_statement(&mut self, instructions: &mut Instructions, statement: &'a Statement) {
        match statement {
            Statement::Variable {
                name,
                ty,
                type_span: _,
                assignment_expr,
                name_span,
            } => {
                let name = name.to_str();
                self.compile_expr(instructions, assignment_expr);
                if ty.is_some() {
                    let loc = self.insert_local_variable(name);
                    instructions.push_ins(Op::StoreLocal { index: loc }, Some(*name_span));
                } else if let Some(loc) = self.get_local_location(name) {
                    instructions.push_ins(Op::StoreLocal { index: loc }, Some(*name_span));
                } else if let Some(loc) = self.get_global_location(name) {
                    instructions.push_ins(Op::StoreGlobal { index: loc }, Some(*name_span));
                } else {
                    unreachable!();
                }
            }
            Statement::If {
                condition,
                is_chained,
                if_block,
                else_block,
            } => {
                let mut condition = condition;
                let mut is_chained = is_chained;
                let mut if_block = if_block;
                let mut else_block = else_block;
                let mut end_patches = Vec::new();

                loop {
                    self.compile_expr(instructions, condition);

                    let condition_patch_loc = instructions.get_loc();
                    instructions.push_ins(Op::JmpIfNot { offset: 0 }, None);

                    self.push_scope();
                    for statement in &**if_block {
                        self.compile_statement(instructions, statement);
                    }
                    self.pop_scope();

                    if !else_block.is_empty() {
                        // Save the patch location from the end of this if
                        // block to the end of the else block or the end of the
                        // last if block
                        end_patches.push(instructions.get_loc());
                        instructions.push_ins(Op::Jmp { offset: 0 }, None);

                        let cur_loc = instructions.get_loc();
                        // jump from the false condtion to the start of the else block
                        instructions
                            .try_patch(
                                Op::JmpIfNot {
                                    offset: Op::calc_offset(condition_patch_loc, cur_loc),
                                },
                                condition_patch_loc,
                            )
                            .expect("Could not patch jump because offset is too large");
                        if *is_chained {
                            debug_assert!(else_block.len() == 1);
                            let [statement] = else_block else {
                                unreachable!()
                            };
                            (condition, is_chained, if_block, else_block) = match statement {
                                Statement::If {
                                    condition,
                                    is_chained,
                                    if_block,
                                    else_block,
                                } => (condition, is_chained, if_block, else_block),
                                _ => unreachable!(),
                            };
                            continue;
                        } else {
                            self.push_scope();
                            for statement in &**else_block {
                                self.compile_statement(instructions, statement);
                            }
                            self.pop_scope();
                        }
                    } else {
                        let cur_loc = instructions.get_loc();
                        // jump from the false condtion to the end of the if statement
                        instructions
                            .try_patch(
                                Op::JmpIfNot {
                                    offset: Op::calc_offset(condition_patch_loc, cur_loc),
                                },
                                condition_patch_loc,
                            )
                            .expect("Could not patch jump because offset is too large");
                    }
                    break;
                }
                let end_loc = instructions.get_loc();
                for end_patch_loc in end_patches {
                    // jump from the end of the each if block to the end of the else block
                    instructions
                        .try_patch(
                            Op::Jmp {
                                offset: Op::calc_offset(end_patch_loc, end_loc),
                            },
                            end_patch_loc,
                        )
                        .expect("Could not patch jump because offset is too large");
                }
            }
            Statement::While { condition, block } => {
                let continue_loc = instructions.get_loc();
                self.compile_expr(instructions, condition);
                let break_patch_loc = instructions.get_loc();
                instructions.push_ins(Op::JmpIfNot { offset: 0 }, None);

                self.while_loop_patches.push((continue_loc, Vec::new()));

                for statement in &**block {
                    self.compile_statement(instructions, statement);
                }
                let end_loc = instructions.get_loc();
                instructions.push_ins(
                    Op::Jmp {
                        offset: Op::calc_offset(end_loc, continue_loc),
                    },
                    None,
                );
                let break_loc = instructions.get_loc();
                instructions
                    .try_patch(
                        Op::JmpIfNot {
                            offset: Op::calc_offset(break_patch_loc, break_loc),
                        },
                        break_patch_loc,
                    )
                    .unwrap();

                for break_patch_loc in self.while_loop_patches.pop().unwrap().1 {
                    instructions
                        .try_patch(
                            Op::Jmp {
                                offset: Op::calc_offset(break_patch_loc, break_loc),
                            },
                            break_patch_loc,
                        )
                        .unwrap();
                }
            }
            // TODO: This should pop the last element if it is a function with a return value
            // There's no correctness issues here, but it will cause the stack
            // frame to grow if theres a lot of functions with return types as
            // statements in a functions
            Statement::Call(expr) => self.compile_expr(instructions, expr),
            Statement::Return {
                return_span: span,
                expr,
            } => {
                if let Some(expr) = expr {
                    self.compile_expr(instructions, expr);
                    instructions.push_ins(Op::ReturnValue, Some(*span));
                } else {
                    instructions.push_ins(Op::ReturnVoid, Some(*span));
                }
            }
            Statement::Break(span) => {
                self.while_loop_patches
                    .last_mut()
                    .unwrap()
                    .1
                    .push(instructions.get_loc());
                instructions.push_ins(Op::Jmp { offset: 0 }, Some(*span));
            }
            Statement::Continue(span) => {
                let continue_loc = self.while_loop_patches.last().unwrap().0;
                instructions.push_ins(
                    Op::Jmp {
                        offset: Op::calc_offset(instructions.get_loc(), continue_loc),
                    },
                    Some(*span),
                );
            }
            Statement::EmptyLine => {}
            Statement::Comment { .. } => {}
        }
    }

    fn compile_expr(&mut self, instructions: &mut Instructions, expr: &'a Expr) {
        match &expr.data {
            ExprData::True => instructions.push_ins(Op::LoadTrue, Some(expr.span)),
            ExprData::False => instructions.push_ins(Op::LoadFalse, Some(expr.span)),
            ExprData::String(value) | ExprData::Resource(value) | ExprData::Entity(value) => {
                let data_loc = instructions.insert_string(value.to_str());
                instructions.push_ins(Op::LoadStr { data_loc }, Some(expr.span));
            }
            ExprData::Number(value, _) => {
                let data_loc = instructions.insert_number(*value);
                instructions.push_ins(Op::LoadNumber { data_loc }, Some(expr.span));
            }
            ExprData::Identifier(name) => {
                let name = name.to_str();
                if let Some(loc) = self.get_local_location(name) {
                    instructions.push_ins(Op::LoadLocal { index: loc }, Some(expr.span));
                } else if let Some(loc) = self.get_global_location(name) {
                    instructions.push_ins(Op::LoadGlobal { index: loc }, Some(expr.span));
                } else {
                    unreachable!();
                }
            }
            ExprData::Binary {
                left,
                right,
                op,
                op_span,
            } => {
                self.compile_expr(instructions, left);
                match op {
                    BinaryOperator::Greater => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::CmpG, Some(*op_span));
                    }
                    BinaryOperator::GreaterEquals => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::CmpGe, Some(*op_span));
                    }
                    BinaryOperator::Less => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::CmpL, Some(*op_span));
                    }
                    BinaryOperator::LessEquals => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::CmpLe, Some(*op_span));
                    }
                    BinaryOperator::Plus => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::Add, Some(*op_span));
                    }
                    BinaryOperator::Minus => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::Sub, Some(*op_span));
                    }
                    BinaryOperator::Multiply => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::Mul, Some(*op_span));
                    }
                    BinaryOperator::Division => {
                        self.compile_expr(instructions, right);
                        instructions.push_ins(Op::Div, Some(*op_span));
                    }
                    BinaryOperator::DoubleEquals => match right.result_type.unwrap() {
                        Type::String => {
                            self.compile_expr(instructions, right);
                            instructions.push_ins(Op::StrEq, Some(*op_span));
                        }
                        Type::Void => unreachable!(),
                        _ => {
                            self.compile_expr(instructions, right);
                            instructions.push_ins(Op::CmpEq, Some(*op_span));
                        }
                    },
                    BinaryOperator::NotEquals => match right.result_type.unwrap() {
                        Type::String => {
                            self.compile_expr(instructions, right);
                            instructions.push_ins(Op::StrEq, Some(*op_span));
                            instructions.push_ins(Op::Not, Some(*op_span));
                        }
                        Type::Void => unreachable!(),
                        _ => {
                            self.compile_expr(instructions, right);
                            instructions.push_ins(Op::CmpNeq, Some(*op_span));
                        }
                    },
                    // JmpIf and JmpIfNot pop the left operand, so each arm leaves exactly one
                    // value behind: the right operand when it ran, or the constant the left
                    // operand already decided. Keeping the left operand on the stack when the
                    // right one runs would leave an extra value under the enclosing call's
                    // arguments and shift them.
                    BinaryOperator::Or => {
                        let skip_loc = instructions.get_loc();
                        instructions.push_ins(Op::JmpIf { offset: 0 }, Some(*op_span));
                        self.compile_expr(instructions, right);
                        let end_loc = instructions.get_loc();
                        instructions.push_ins(Op::Jmp { offset: 0 }, Some(*op_span));
                        instructions
                            .try_patch(
                                Op::JmpIf {
                                    offset: Op::calc_offset(skip_loc, instructions.get_loc()),
                                },
                                skip_loc,
                            )
                            .unwrap();
                        instructions.push_ins(Op::LoadTrue, Some(*op_span));
                        instructions
                            .try_patch(
                                Op::Jmp {
                                    offset: Op::calc_offset(end_loc, instructions.get_loc()),
                                },
                                end_loc,
                            )
                            .unwrap();
                    }
                    BinaryOperator::And => {
                        let skip_loc = instructions.get_loc();
                        instructions.push_ins(Op::JmpIfNot { offset: 0 }, Some(*op_span));
                        self.compile_expr(instructions, right);
                        let end_loc = instructions.get_loc();
                        instructions.push_ins(Op::Jmp { offset: 0 }, Some(*op_span));
                        instructions
                            .try_patch(
                                Op::JmpIfNot {
                                    offset: Op::calc_offset(skip_loc, instructions.get_loc()),
                                },
                                skip_loc,
                            )
                            .unwrap();
                        instructions.push_ins(Op::LoadFalse, Some(*op_span));
                        instructions
                            .try_patch(
                                Op::Jmp {
                                    offset: Op::calc_offset(end_loc, instructions.get_loc()),
                                },
                                end_loc,
                            )
                            .unwrap();
                    }
                }
            }
            ExprData::Unary { op, expr, op_span } => {
                self.compile_expr(instructions, expr);
                match op {
                    UnaryOperator::Not => instructions.push_ins(Op::Not, Some(*op_span)),
                    // TODO: Add Negate instruction to do this in a single instruction
                    UnaryOperator::Minus => {
                        let data_loc = instructions.insert_number(-1.);
                        instructions.push_ins(Op::LoadNumber { data_loc }, Some(*op_span));
                        instructions.push_ins(Op::Mul, Some(*op_span));
                    }
                }
            }
            ExprData::Call {
                receiver: None,
                name,
                args,
                ptr: None,
                name_span,
                generics: _,
            } => {
                let args_count = args.len();
                if args_count > u16::MAX as usize {
                    panic!(
                        "cannot have more than {} arguments in a helper functions",
                        u16::MAX
                    );
                }
                for argument in &**args {
                    self.compile_expr(instructions, argument);
                }

                let data_loc = instructions
                    .get_helper_fn_info(name.to_str())
                    .unwrap_or_else(|| {
                        self.helper_fn_patches
                            .push((instructions.get_loc(), name.to_str()));
                        0
                    });
                instructions.push_ins(Op::CallHelperFunction { data_loc }, Some(*name_span));
            }
            ExprData::Call {
                receiver: Some(_),
                name: _,
                args: _,
                ptr: None,
                name_span: _,
                generics: _,
            } => {
                unreachable!();
            }
            ExprData::Call {
                receiver,
                name,
                args,
                ptr: Some(ptr),
                name_span,
                generics,
            } => {
                let args_count;
                if let Some(receiver) = receiver {
                    args_count = args.len() + 1;
                    self.compile_expr(instructions, receiver);
                } else {
                    args_count = args.len();
                }
                for argument in &**args {
                    self.compile_expr(instructions, argument);
                }

                let has_return = *expr.result_type.unwrap() != Type::Void;
                let data_loc = instructions.insert_game_fn_data(HostFnData {
                    name: name.to_ntstr(),
                    args_count: args_count as u32,
                    generics,
                    ptr: *ptr,
                });

                instructions.push_ins(
                    Op::CallGameFunction {
                        has_return,
                        data_loc,
                    },
                    Some(*name_span),
                );
            }
            ExprData::Parenthesized(expr) => self.compile_expr(instructions, expr),
        }
    }

    fn insert_global_variable(&mut self, name: &'a str) -> u32 {
        let check = self.globals.insert(name, self.globals.len() as u32);
        debug_assert!(check.is_none());
        (self.globals.len() - 1) as u32
    }

    fn insert_local_variable(&mut self, name: &'a str) -> u32 {
        let check = self
            .locals
            .last_mut()
            .unwrap()
            .insert(name, self.current_scope_size as u32);
        debug_assert!(check.is_none());
        self.current_scope_size += 1;
        if self.current_scope_size > u32::MAX as usize {
            panic!("Cannot have more than {} local variables", u32::MAX);
        }
        self.locals_size_max = std::cmp::max(self.locals_size_max, self.current_scope_size as u32);
        (self.current_scope_size - 1) as u32
    }

    fn pop_scope(&mut self) {
        self.locals.pop().unwrap();
        self.current_scope_size = self.locals_sizes.pop().unwrap();
    }

    fn push_scope(&mut self) {
        self.locals.push(HashMap::new());
        self.locals_sizes.push(self.current_scope_size);
    }

    fn get_local_location(&self, name: &str) -> Option<u32> {
        self.locals.iter().rev().find_map(|x| x.get(name)).copied()
    }

    fn get_global_location(&self, name: &str) -> Option<u32> {
        self.globals.get(name).copied()
    }
}

#[derive(Debug)]
struct CompiledFile {
    instructions: Instructions,
    globals_size: usize,
    /// The mode this file's code runs in, decided when it was compiled. It is
    /// per file: a file this one calls into runs in its own mode.
    mode: Mode,
    data: ErasedXar,
}

pub struct BytecodeBackend {
    files: RefCell<Vec<CompiledFile>>,
    stacks: RefCell<Vec<Stack>>,
    // Safety: The strings in the stack frames are stored within self.files, so
    // their actual lifetime is not `'static`
    call_stack: SharedVec<StackFrame<'static>>,
    error_arenas: RefCell<Vec<Arena>>,
    invocation_depth: Cell<usize>,
    is_errorring: Cell<bool>,
}

// SAFETY: The raw pointers in BytecodeBackend only point into memory it owns:
// the `*const Op`s in its stacks point into the instructions in `files`, and
// each ErasedXar owns its chunks. Nothing depends on the thread it was created
// on. A `Value::custom_type` pointer comes from the host's game functions, and
// whether it can be used from another thread is the host's responsibility, like
// any other raw pointer passed through the C API. It isn't Sync, since its
// RefCells and Cells can only be used by one thread at a time
unsafe impl Send for BytecodeBackend {}

impl BytecodeBackend {
    pub const fn new() -> Self {
        Self {
            files: RefCell::new(Vec::new()),
            stacks: RefCell::new(Vec::new()),
            call_stack: SharedVec::new(),
            error_arenas: RefCell::new(Vec::new()),
            invocation_depth: Cell::new(0),
            is_errorring: Cell::new(false),
        }
    }

    /// # Safety:
    /// The instruction stream must be valid
    ///
    /// `mode` is the mode of the file the instruction stream belongs to, which
    /// decides whether the time limit, the recursion limit and host function
    /// errors stop the code.
    #[expect(clippy::too_many_arguments)]
    unsafe fn run<GrugState: State>(
        &self,
        stack: &mut Stack,
        state: &GrugState,
        globals: &[Cell<Value>],
        instructions: &Instructions,
        locals_size: u32,
        start_loc: usize,
        mode: Mode,
    ) -> Option<Value> {
        let nested = self.invocation_depth.get() > 0;
        let outer_errorring = self.is_errorring.get();
        self.invocation_depth.set(self.invocation_depth.get() + 1);
        self.is_errorring.set(false);
        let ret_val = unsafe {
            self.run_inner(
                stack,
                state,
                globals,
                instructions,
                locals_size,
                start_loc,
                mode,
            )
        };
        self.invocation_depth.set(self.invocation_depth.get() - 1);
        self.is_errorring.set(if nested {
            outer_errorring || self.is_errorring.get()
        } else {
            false
        });
        ret_val
    }

    #[expect(clippy::too_many_arguments)]
    unsafe fn run_inner<GrugState: State>(
        &self,
        stack: &mut Stack,
        state: &GrugState,
        globals: &[Cell<Value>],
        instructions: &Instructions,
        locals_size: u32,
        start_loc: usize,
        mode: Mode,
    ) -> Option<Value> {
        // Hoisted so the three checks below cost one compare per instruction in
        // safe mode, and nothing in unsafe mode
        let safe = mode.is_safe();
        let mut stream = instructions.stream[start_loc..].as_ptr().cast::<Op>();
        let start_time = Instant::now();
        stack
            .values
            .resize(stack.rbp + locals_size as usize, Value { void: () });
        let mut i_count: usize = 1;
        loop {
            // Kept so the time limit can name the instruction that just ran
            // even after a jump has moved `stream` off the linear path.
            let ins_ptr = stream;
            let ins = unsafe { *stream };
            stream = unsafe { stream.add(1) };
            match ins {
                Op::ReturnVoid => {
                    stack.values.truncate(stack.rbp);
                    self.call_stack.pop();
                    if let Some((rbp, ip)) = stack.stack_frames.pop() {
                        stack.rbp = rbp;
                        stream = ip;
                    } else {
                        return Some(Value { void: () });
                    }
                }
                Op::ReturnValue => {
                    let ret_val = unsafe { stack.values.pop().unwrap_unchecked() };
                    stack.values.truncate(stack.rbp);
                    self.call_stack.pop();
                    if let Some((rbp, ip)) = stack.stack_frames.pop() {
                        stack.values.push(ret_val);
                        stack.rbp = rbp;
                        stream = ip;
                    } else {
                        return Some(ret_val);
                    }
                }
                Op::LoadNumber { data_loc } => unsafe {
                    stack.values.push(Value {
                        number: instructions
                            .constants
                            .get_unchecked(data_loc as usize)
                            .number,
                    })
                },
                Op::LoadStr { data_loc } => unsafe {
                    stack.values.push(Value {
                        string: instructions
                            .constants
                            .get_unchecked(data_loc as usize)
                            .string,
                    })
                },
                Op::LoadFalse => stack.values.push(Value { bool: 0 }),
                Op::LoadTrue => stack.values.push(Value { bool: 1 }),
                Op::Add | Op::Sub | Op::Mul | Op::Div => {
                    let second = unsafe { stack.values.pop().unwrap_unchecked().number };
                    let first = unsafe { stack.values.pop().unwrap_unchecked().number };
                    let value = match ins {
                        Op::Add => first + second,
                        Op::Sub => first - second,
                        Op::Mul => first * second,
                        Op::Div => first / second,
                        _ => unreachable!(),
                    };
                    stack.values.push(Value { number: value });
                }
                Op::Not => {
                    let value = unsafe { stack.values.pop().unwrap_unchecked().bool };
                    stack.values.push(Value {
                        bool: (value == 0) as u8,
                    });
                }
                Op::CmpEq | Op::CmpNeq => {
                    let second = unsafe { stack.values.pop().unwrap_unchecked().bytes };
                    let first = unsafe { stack.values.pop().unwrap_unchecked().bytes };
                    let value = match ins {
                        Op::CmpEq => first == second,
                        Op::CmpNeq => first != second,
                        _ => unreachable!(),
                    };
                    stack.values.push(Value { bool: value as u8 });
                }
                Op::StrEq => {
                    let second = unsafe { stack.values.pop().unwrap_unchecked().string };
                    let first = unsafe { stack.values.pop().unwrap_unchecked().string };
                    stack.values.push(Value {
                        bool: (first == second) as u8,
                    });
                }
                Op::CmpG | Op::CmpGe | Op::CmpL | Op::CmpLe => {
                    let second = unsafe { stack.values.pop().unwrap_unchecked().number };
                    let first = unsafe { stack.values.pop().unwrap_unchecked().number };
                    let value = match ins {
                        Op::CmpG => first > second,
                        Op::CmpGe => first >= second,
                        Op::CmpL => first < second,
                        Op::CmpLe => first <= second,
                        _ => unreachable!(),
                    };
                    stack.values.push(Value { bool: value as u8 });
                }
                Op::LoadGlobal { index } => {
                    stack
                        .values
                        .push(unsafe { globals.get_unchecked(index as usize) }.get());
                }
                Op::StoreGlobal { index } => {
                    unsafe {
                        globals
                            .get_unchecked(index as usize)
                            .set(stack.values.pop().unwrap_unchecked())
                    };
                }
                Op::Jmp { offset } => {
                    stream = unsafe { stream.offset(offset as isize) };
                }
                Op::JmpIf { offset } => {
                    if unsafe { stack.values.pop().unwrap_unchecked().bool } != 0 {
                        stream = unsafe { stream.offset(offset as isize) };
                    }
                }
                Op::JmpIfNot { offset } => {
                    if unsafe { stack.values.pop().unwrap_unchecked().bool } == 0 {
                        stream = unsafe { stream.offset(offset as isize) };
                    }
                }
                Op::LoadLocal { index } => {
                    let value = unsafe {
                        *stack
                            .values
                            .get(stack.rbp + index as usize)
                            .unwrap_unchecked()
                    };
                    stack.values.push(value);
                }
                Op::StoreLocal { index } => {
                    let value = unsafe { stack.values.pop().unwrap_unchecked() };
                    *unsafe {
                        stack
                            .values
                            .get_mut(stack.rbp + index as usize)
                            .unwrap_unchecked()
                    } = value;
                }
                Op::CallHelperFunction { data_loc } => {
                    let GrugFnData {
                        args_count,
                        locals_size,
                        location,
                        name,
                    } = unsafe { instructions.constants[data_loc as usize].local_fn_data };
                    stack.stack_frames.push((stack.rbp, stream));
                    let offset = unsafe {
                        stream.offset_from_unsigned(instructions.stream.as_ptr().cast()) - 1
                    };
                    let call_span = unsafe { *instructions.debug_info.get_unchecked(offset) };
                    // update the last stack frame to point at the current location
                    self.call_stack.push(StackFrame {
                        span: call_span,
                        // SAFETY: We always push a value to the call stack before entering this function
                        ..unsafe { self.call_stack.pop().unwrap_unchecked() }
                    });
                    // push the next stack frame
                    self.call_stack.push(StackFrame {
                        // The callee's span starts at its call site, so an
                        // error raised before the callee makes a call of its
                        // own, such as the recursion check below, reports the
                        // call that entered it instead of a sentinel.
                        span: call_span,
                        fn_name: name.as_ntstrptr(),
                        file_path: Some(instructions.path),
                        file_text: instructions.file_text.as_ntstrptr(),
                    });
                    stack.rbp = stack.values.len() - args_count as usize;
                    stack
                        .values
                        .resize(stack.rbp + locals_size as usize, Value { void: () });
                    stream = unsafe { instructions.stream.as_ptr().cast::<Op>().add(location) };
                    if safe && self.call_stack.len() >= MAX_RECURSION_LIMIT {
                        self.raise_runtime_error_inner(
                            state,
                            RuntimeErrorKind::StackOverflow,
                            "Stack overflow, so check for accidental infinite recursion",
                            None,
                        );
                        return None;
                    }
                }
                Op::CallGameFunction {
                    has_return,
                    data_loc,
                } => {
                    let HostFnData {
                        args_count,
                        generics,
                        ptr,
                        name,
                    } = unsafe { instructions.constants[data_loc as usize].host_fn_data };

                    let offset = unsafe {
                        stream.offset_from_unsigned(instructions.stream.as_ptr().cast()) - 1
                    };
                    // update the last stack frame to point at the current location
                    self.call_stack.push(StackFrame {
                        span: unsafe { *instructions.debug_info.get_unchecked(offset) },
                        // SAFETY: We always push a value to the call stack before entering this function
                        ..unsafe { self.call_stack.pop().unwrap_unchecked() }
                    });
                    // push the next stack frame
                    self.call_stack.push(StackFrame {
                        span: unsafe { *instructions.debug_info.get_unchecked(offset) },
                        fn_name: name.as_ntstrptr(),
                        file_path: None,
                        file_text: instructions.file_text.as_ntstrptr(),
                    });

                    let value = unsafe {
                        (ptr)(
                            state as *const _ as _,
                            stack
                                .values
                                .as_ptr()
                                .add(stack.values.len() - args_count as usize),
                            generics as *const _ as _,
                        )
                    };
                    self.call_stack.pop();
                    stack
                        .values
                        .truncate(stack.values.len() - args_count as usize);
                    if has_return {
                        stack.values.push(value);
                    }
                    // Unsafe mode keeps the error the host function reported, and
                    // that the host's error handler was called for, but lets the
                    // script carry on with the value the host function returned.
                    if safe && self.is_errorring.get() {
                        return None;
                    }
                }
            }
            if safe
                && i_count & 0xFFFFF == 0
                && start_time.elapsed() > Duration::from_millis(ON_FN_TIME_LIMIT)
            {
                // The instruction that just ran is the one this backend was
                // spending its time on, so report its span. The last frame's
                // span is the frame's last call site, which a loop or straight
                // line code has not updated since the frame was entered.
                let mut offset = unsafe {
                    ins_ptr.offset_from_unsigned(instructions.stream.as_ptr().cast())
                };
                // Jumps and the compiler's other synthesized instructions have
                // no span, so report the nearest earlier instruction that has
                // one. For a `while true` loop that is its condition, whichever
                // of the loop's instructions the check lands on, which is what
                // keeps the reported position the same on machines that reach
                // the limit after a different number of instructions.
                let span = loop {
                    let span = unsafe { *instructions.debug_info.get_unchecked(offset) };
                    if span.line != 0 || offset == start_loc {
                        break span;
                    }
                    offset -= 1;
                };
                self.raise_runtime_error_inner(
                    state,
                    RuntimeErrorKind::TimeLimitExceeded,
                    "Took longer than 100 milliseconds to run",
                    Some(span),
                );
                return None;
            }
            i_count += 1;
        }
    }

    fn raise_runtime_error_inner<GrugState: State>(
        &self,
        state: &GrugState,
        kind: RuntimeErrorKind,
        message: &str,
        span: Option<SourceSpan>,
    ) {
        self.is_errorring.set(true);
        let mut arena = self.error_arenas.borrow_mut().pop().unwrap_or_default();
        arena.clear();

        let call_stack = unsafe { self.call_stack.as_slice_unsafe() };
        let last_frame = *call_stack.last().expect("call_stack cannot be empty");
        let fn_name = call_stack
            .iter()
            .rev()
            .flat_map(|frame| frame.file_path.map(|_| frame.fn_name))
            .find(|fn_name| !fn_name.to_str().starts_with("_"))
            .expect("must have at least one export function call")
            .to_str();
        let span = span.unwrap_or(last_frame.span);
        let script_path = call_stack
            .iter()
            .rev()
            .flat_map(|frame| frame.file_path)
            .next()
            .expect("must have at least one grug stack frame");

        let mut frames = ArenaVec::with_capacity_in(call_stack.len() - 1, &arena);
        frames.extend_from_slice(&call_stack[..call_stack.len() - 1]);
        let frames = frames.leak();

        let script_path = script_path.to_osstr();
        let error = RuntimeError::new_error_in(
            kind,
            frames,
            fn_name,
            script_path,
            span,
            last_frame.file_text.to_str(),
            message,
            &arena,
        );
        state.handle_runtime_error(&error);

        self.error_arenas.borrow_mut().push(arena);
    }
}

impl Default for BytecodeBackend {
    fn default() -> Self {
        Self::new()
    }
}

impl Backend for BytecodeBackend {
    #[inline]
    fn insert_file(&self, id: FileId, file: &GrugAst, mode: Mode) {
        let path = file.file_path.to_osstr();
        let compiled_file = Compiler::compile(file, path, mode);
        let mut files = self.files.borrow_mut();
        if let Some(old_file) = files.get_mut(id.0 as usize) {
            *old_file = compiled_file;
        } else if files.len() == id.0 as usize {
            files.push(compiled_file);
        } else {
            unreachable!(
                "GrugScriptIds must be contigious, Expected {}, got {}",
                files.len(),
                id.0
            );
        }
    }

    #[inline]
    fn init_entity<GrugState: State>(&self, state: &GrugState, entity: &GrugEntity) -> bool {
        let files = self.files.borrow();
        let file = files
            .get(entity.file_id.0 as usize)
            .expect("file already compiled");

        let globals = unsafe {
            &*file
                .data
                .get_slot()
                .write_slice(file.globals_size, Cell::new(Value { void: () }))
        };
        let mut stack = self.stacks.borrow_mut().pop().unwrap_or_else(Stack::new);
        stack.values.push(Value { id: entity.id });

        // SAFETY: These strings are only invalided when a new file is added.
        // These strings are removed from self by the time that happens
        //
        // TODO: I don't think this is panic safe
        let old_len = self.call_stack.len();
        self.call_stack.push(StackFrame {
            fn_name: nt!("init_globals").as_ntstrptr(),
            file_path: Some(file.instructions.path),
            span: SourceSpan { line: 0, offset: 0 },
            file_text: file.instructions.file_text.as_ntstrptr(),
        });

        let ret_val =
            unsafe { self.run(&mut stack, state, globals, &file.instructions, 1, 0, file.mode) }
                .is_some();

        // Make sure that any stack frames pushed by subsequent code are
        // popped. This way code inside the run function doesn't have to worry
        // about popping recursive function calls
        self.call_stack.truncate(old_len);

        entity.members.set(NonNull::from_ref(globals).cast::<()>());

        stack = stack.reset();
        self.stacks.borrow_mut().push(stack);
        ret_val
    }

    #[inline]
    fn clear_entities(&mut self) {
        for file in self.files.get_mut().iter_mut() {
            file.data.clear();
        }
    }

    #[inline]
    unsafe fn destroy_entity_data(&self, entity: &GrugEntity) {
        let files = self.files.borrow();
        let file = files
            .get(entity.file_id.0 as usize)
            .expect("file already compiled");

        // This pointer is guaranteed to point within file.data because we only ever set it to file.data.
        // The only case were it may point to something else is if the entity
        // is uninitialized. That is handled by the precondition (entity must be initialized)
        let data_ptr = ErasedPtr::from_ptr(entity.members.get());

        // Sanity check. Should never fire and we don't want this overhead in release mode
        debug_assert!(file.data.contains(data_ptr));
        // SAFETY: data_ptr belongs to data_ptr
        unsafe { file.data.delete(data_ptr) };
    }

    #[inline]
    unsafe fn call_on_function_raw<GrugState: State>(
        &self,
        state: &GrugState,
        entity: &GrugEntity,
        on_fn_index: usize,
        values: *const Value,
    ) -> bool {
        let files = self.files.borrow();
        let file = files
            .get(entity.file_id.0 as usize)
            .expect("file already compiled");

        let globals = unsafe {
            std::slice::from_raw_parts(
                entity.members.get().cast::<Cell<Value>>().as_ptr(),
                file.globals_size,
            )
        };
        let mut stack = self.stacks.borrow_mut().pop().unwrap_or_else(Stack::new);
        let Some(export_fn_info) = file.instructions.on_fn_locations[on_fn_index + 1] else {
            return false;
        };
        for i in 0..(export_fn_info.args_count as usize) {
            unsafe { stack.values.push(*values.add(i)) }
        }

        // SAFETY: These strings are only invalided when a new file is added.
        // These strings are removed from self by the time that happens
        //
        // TODO: I don't think this is panic safe
        let old_len = self.call_stack.len();
        self.call_stack.push(StackFrame {
            fn_name: unsafe {
                std::mem::transmute::<NTStrPtr, NTStrPtr<'static>>(
                    export_fn_info.name.as_ntstrptr(),
                )
            },
            file_path: Some(file.instructions.path),
            span: SourceSpan { line: 0, offset: 0 },
            file_text: file.instructions.file_text.as_ntstrptr(),
        });
        let ret_val = unsafe {
            self.run(
                &mut stack,
                state,
                globals,
                &file.instructions,
                export_fn_info.locals_size,
                export_fn_info.location,
                file.mode,
            )
        }
        .is_some();
        // Make sure that any stack frames pushed by subsequent code are
        // popped. This way code inside the run function doesn't have to worry
        // about popping recursive function calls
        self.call_stack.truncate(old_len);

        stack = stack.reset();
        self.stacks.borrow_mut().push(stack);
        ret_val
    }

    #[inline]
    fn call_on_function<GrugState: State>(
        &self,
        state: &GrugState,
        entity: &GrugEntity,
        on_fn_index: usize,
        values: &[Value],
    ) -> bool {
        let files = self.files.borrow();
        let file = files
            .get(entity.file_id.0 as usize)
            .expect("file already compiled");

        let globals = unsafe {
            std::slice::from_raw_parts(
                entity.members.get().cast::<Cell<Value>>().as_ptr(),
                file.globals_size,
            )
        };
        let mut stack = self.stacks.borrow_mut().pop().unwrap_or_else(Stack::new);
        let Some(Some(export_fn_info)) = file.instructions.on_fn_locations.get(on_fn_index + 1)
        else {
            return false;
        };
        if values.len() != export_fn_info.args_count as usize {
            return false;
        }
        for value in values {
            stack.values.push(*value)
        }

        // SAFETY: These strings are only invalided when a new file is added.
        // These strings are removed from self by the time that happens
        //
        // TODO: I don't think this is panic safe
        let old_len = self.call_stack.len();
        self.call_stack.push(StackFrame {
            fn_name: unsafe {
                std::mem::transmute::<NTStrPtr, NTStrPtr<'static>>(
                    export_fn_info.name.as_ntstrptr(),
                )
            },
            file_path: Some(file.instructions.path),
            span: SourceSpan { line: 0, offset: 0 },
            file_text: file.instructions.file_text.as_ntstrptr(),
        });

        let ret_val = unsafe {
            self.run(
                &mut stack,
                state,
                globals,
                &file.instructions,
                export_fn_info.locals_size,
                export_fn_info.location,
                file.mode,
            )
        }
        .is_some();

        // Make sure that any stack frames pushed by subsequent code are
        // popped. This way code inside the run function doesn't have to worry
        // about popping recursive function calls
        self.call_stack.truncate(old_len);

        stack = stack.reset();
        self.stacks.borrow_mut().push(stack);
        ret_val
    }

    fn raise_runtime_error<GrugState: State>(&self, state: &GrugState, message: &str) {
        self.raise_runtime_error_inner(state, RuntimeErrorKind::HostFnError, message, None);
    }
}

#[derive(Debug, Clone, Copy)]
#[repr(u8)]
enum Op {
    ReturnVoid = 0x00,
    ReturnValue,
    LoadNumber { data_loc: u32 },
    LoadStr { data_loc: u32 },
    LoadFalse,
    LoadTrue,
    // Pop,
    Add,
    Sub,
    Mul,
    Div,
    // And,
    // Or,
    Not,
    CmpEq,
    CmpNeq,
    StrEq,
    CmpG,
    CmpGe,
    CmpL,
    CmpLe,
    // PrintStr,
    LoadGlobal { index: u32 },
    StoreGlobal { index: u32 },
    Jmp { offset: i32 },
    JmpIfNot { offset: i32 },
    JmpIf { offset: i32 },
    LoadLocal { index: u32 },
    StoreLocal { index: u32 },
    CallHelperFunction { data_loc: u32 },
    CallGameFunction { has_return: bool, data_loc: u32 },
}

impl Op {
    fn calc_offset(from: usize, to: usize) -> i32 {
        let offset_from_start = to as isize - from as isize;
        // opcode is 1 byte, offset fits in two bytes
        if offset_from_start.abs() > i32::MAX as isize {
            panic!(
                "offset {} greater than max allowed {}",
                offset_from_start.abs(),
                i32::MAX
            );
        }
        (offset_from_start - 1) as i32
    }
}

#[derive(Copy, Clone)]
struct GrugFnData<'a> {
    name: &'a NTStr,
    args_count: u32,
    locals_size: u32,
    location: usize,
}

#[derive(Copy, Clone)]
struct HostFnData<'a> {
    name: &'a NTStr,
    args_count: u32,
    // This is actually 'static
    generics: &'static [Type<'static>],
    ptr: ErasedHostFn,
}

union ConstantData<'a> {
    number: f64,
    string: NTStrPtr<'a>,
    local_fn_data: GrugFnData<'a>,
    host_fn_data: HostFnData<'a>,
}

struct Instructions {
    // TODO: Maybe this should be hoisted up to CompiledFile
    /// Can be converted into an OsStr
    path: NTOsStrPtr<'static>,
    // TODO: same here
    file_text: &'static NTStr,
    stream: Vec<Op>,
    debug_info: Vec<SourceSpan>,
    on_fn_locations: Vec<
        // not actually static
        Option<GrugFnData<'static>>,
    >,
    constants: Vec<ConstantData<'static>>,
    helper_fn_locations: HashMap<&'static str, /* constant location */ u32>,
    game_fn_locations: HashMap<
        (/* HostFn as usize */ ErasedHostFn, &'static [Type<'static>]),
        /* constant location */ u32,
    >,
    // SAFETY: Strings are not 'static allocated within self._arena
    fn_labels: HashMap<usize, &'static str>,
    // SAFETY: Strings are not 'static allocated within self._arena
    strings: HashMap<&'static NTStr, u32>,
    _arena: Arena,
}

impl Instructions {
    fn new(path: &OsStr, file_text: &str) -> Self {
        let arena = Arena::new();
        let path = arena.copy_osstr_into_nt(path).as_ntosstrptr();
        let file_text = arena.copy_str_into_nt(file_text);
        Self {
            path: unsafe { std::mem::transmute::<NTOsStrPtr, NTOsStrPtr<'static>>(path) },
            file_text: unsafe { std::mem::transmute::<&NTStr, &'static NTStr>(file_text) },
            stream: Vec::new(),
            debug_info: Vec::new(),
            on_fn_locations: Vec::new(),
            constants: Vec::new(),
            helper_fn_locations: HashMap::new(),
            game_fn_locations: HashMap::new(),
            fn_labels: HashMap::new(),
            strings: HashMap::new(),
            // jumps_count: 0,
            // jumps_start: HashMap::new(),
            // jumps_end: HashMap::new(),
            _arena: arena,
        }
    }

    fn push_ins(&mut self, ins: Op, source_location: Option<SourceSpan>) {
        self.stream.push(ins);
        self.debug_info
            .push(source_location.unwrap_or(SourceSpan { offset: 0, line: 0 }));
        debug_assert_eq!(self.stream.len(), self.debug_info.len());
    }

    fn insert_string(&mut self, string: &'_ str) -> u32 {
        self.strings.get(string).copied().unwrap_or_else(|| {
            let ret_val = self.constants.len();
            // SAFETY: bite me
            let string = unsafe {
                std::mem::transmute::<&NTStr, &'static NTStr>(self._arena.copy_str_into_nt(string))
            };

            self.strings.insert(string, ret_val as u32);
            // SAFETY: This string cannot last longer than self
            self.constants.push(ConstantData {
                string: unsafe { string.as_ntstrptr().detach_lifetime() },
            });

            assert!(
                ret_val < u32::MAX as usize,
                "internal error: script has more than {} constants",
                u32::MAX
            );
            ret_val as u32
        })
    }

    fn insert_number(&mut self, number: f64) -> u32 {
        let ret_val = self.constants.len();
        self.constants.push(ConstantData { number });
        assert!(
            ret_val < u32::MAX as usize,
            "internal error: script has more than {} constants",
            u32::MAX
        );
        ret_val as u32
    }

    #[allow(unused)]
    fn clear(&mut self) {
        self.stream.clear();
        self.on_fn_locations.clear();
        self.constants.clear();
        self.helper_fn_locations.clear();
        self.game_fn_locations.clear();
        self.fn_labels.clear();
        self.strings.clear();
        // self.jumps_count = 0;
        // self.jumps_end.clear();
        // self.jumps_start.clear();
    }

    fn get_jump_ends(&self) -> HashMap<usize, usize> {
        let mut jumps = HashMap::new();
        for ins in &self.stream {
            // address of ins is within self.stream
            let addr = unsafe { (ins as *const Op).offset_from(self.stream.as_ptr()) };
            match ins {
                Op::Jmp { offset } | Op::JmpIf { offset } | Op::JmpIfNot { offset } => {
                    // This will never underflow for a well formed program
                    debug_assert!(addr + 1 + *offset as isize >= 0);
                    let cur_len = jumps.len();
                    jumps
                        .entry((addr + 1 + *offset as isize) as usize)
                        .or_insert(cur_len);
                }
                _ => (),
            }
        }
        jumps
    }

    fn insert_on_fn(&mut self, index: usize, info: GrugFnData) {
        // SAFETY: we never give out a static str
        let name = unsafe {
            std::mem::transmute::<&NTStr, &'static NTStr>(self._arena.copy_str_into_nt(info.name))
        };
        let info = GrugFnData { name, ..info };
        if self.on_fn_locations.len() <= index {
            self.on_fn_locations.resize(index + 1, None);
        }
        self.on_fn_locations[index] = Some(info);
        self.fn_labels.insert(info.location, info.name);
    }

    fn get_helper_fn_info(&mut self, name: &str) -> Option<u32> {
        self.helper_fn_locations.get(name).copied()
    }

    fn insert_helper_fn(&mut self, name: &str, args_count: u32, locals_size: u32, location: usize) {
        // SAFETY: we never give out a static str
        let name = unsafe {
            std::mem::transmute::<&NTStr, &'static NTStr>(self._arena.copy_str_into_nt(name))
        };
        let const_location = self.constants.len();
        assert!(const_location < u32::MAX as usize);
        self.constants.push(ConstantData {
            local_fn_data: GrugFnData {
                name,
                args_count,
                locals_size,
                location,
            },
        });
        self.helper_fn_locations.insert(name, const_location as u32);
        self.fn_labels.insert(location, name);
    }

    fn insert_game_fn_data(&mut self, info: HostFnData) -> u32 {
        let name = unsafe {
            std::mem::transmute::<&NTStr, &'static NTStr>(self._arena.copy_str_into_nt(info.name))
        };
        *self
            .game_fn_locations
            .entry((info.ptr, info.generics))
            .or_insert_with(|| {
                let ret_val = self.constants.len();
                self.constants.push(ConstantData {
                    host_fn_data: HostFnData { name, ..info },
                });
                assert!(
                    ret_val < u32::MAX as usize,
                    "internal error: script has more than {} constants",
                    u32::MAX
                );
                ret_val as u32
            })
    }

    fn get_loc(&self) -> usize {
        self.stream.len()
    }

    fn try_patch(&mut self, op: Op, location: usize) -> Option<()> {
        match (self.stream.get_mut(location)?, op) {
            (Op::Jmp { offset: patch }, Op::Jmp { offset })
            | (Op::JmpIf { offset: patch }, Op::JmpIf { offset })
            | (Op::JmpIfNot { offset: patch }, Op::JmpIfNot { offset }) => {
                *patch = offset;
                Some(())
            }
            (
                Op::CallHelperFunction {
                    data_loc: patch_data_loc,
                },
                Op::CallHelperFunction { data_loc },
            ) => {
                *patch_data_loc = data_loc;
                Some(())
            }
            _ => None,
        }
    }
}

impl std::fmt::Debug for Instructions {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.debug_list().entries(self.stream.iter()).finish()
    }
}

impl std::fmt::Display for Instructions {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let jumps_end = self.get_jump_ends();
        let mut last_line = None;
        for (addr, (ins, location)) in self.stream.iter().zip(&self.debug_info).enumerate() {
            match (&mut last_line, location) {
                // offset 0, line 0 can only happen if there is no debug info
                (_, SourceSpan { offset: 0, line: 0 }) => (),
                (None, location) => {
                    writeln!(f, "// {}", location.get_source_line(self.file_text).trim())?;
                    last_line = Some(location.line);
                }
                (Some(last_line), location) if location.line != *last_line => {
                    writeln!(f, "// {}", location.get_source_line(self.file_text).trim())?;
                    *last_line = location.line;
                }
                _ => (),
            }
            if let Some(name) = self.fn_labels.get(&{ addr }) {
                writeln!(f, "{}:", name)?;
            }
            if let Some(label) = jumps_end.get(&{ addr }) {
                writeln!(f, "L_{}: ", label)?;
            }

            let end_addr = addr as isize + 1;
            write!(f, " 0x{:08x} ", addr)?;
            match ins {
                Op::ReturnVoid => write!(f, "ReturnVoid"),
                Op::ReturnValue => write!(f, "ReturnValue"),
                Op::LoadStr { data_loc } => write!(f, "LoadStr {:?}", unsafe {
                    self.constants
                        .get_unchecked(*data_loc as usize)
                        .string
                        .to_str()
                }),
                Op::LoadNumber { data_loc } => write!(f, "Load {:?}", unsafe {
                    self.constants.get_unchecked(*data_loc as usize).number
                }),
                Op::LoadFalse => write!(f, "LoadFalse"),
                Op::LoadTrue => write!(f, "LoadTrue"),
                // Op::Pop => write!(f, "Pop"),
                Op::Add => write!(f, "Add"),
                Op::Sub => write!(f, "Sub"),
                Op::Mul => write!(f, "Mul"),
                Op::Div => write!(f, "Div"),
                // Op::And => write!(f, "And"),
                // Op::Or => write!(f, "Or"),
                Op::Not => write!(f, "Not"),
                Op::CmpEq => write!(f, "CmpEq"),
                Op::CmpNeq => write!(f, "CmpNeq"),
                Op::StrEq => write!(f, "StrEq"),
                Op::CmpG => write!(f, "CmpG"),
                Op::CmpGe => write!(f, "CmpGe"),
                Op::CmpL => write!(f, "CmpL"),
                Op::CmpLe => write!(f, "CmpLe"),
                // Op::PrintStr => write!(f, "PrintStr"),
                Op::LoadGlobal { index } => write!(f, "LoadGlobal {}", index),
                Op::StoreGlobal { index } => write!(f, "StoreGlobal {}", index),
                Op::Jmp { offset } => write!(
                    f,
                    "Jmp L_{}",
                    jumps_end
                        .get(&((end_addr + *offset as isize) as usize))
                        .unwrap()
                ),
                Op::JmpIf { offset } => write!(
                    f,
                    "JmpIf L_{}",
                    jumps_end
                        .get(&((end_addr + *offset as isize) as usize))
                        .unwrap()
                ),
                Op::JmpIfNot { offset } => write!(
                    f,
                    "JmpIfNot L_{}",
                    jumps_end
                        .get(&((end_addr + *offset as isize) as usize))
                        .unwrap()
                ),
                Op::LoadLocal { index } => write!(f, "LoadLocal {}", index),
                Op::StoreLocal { index } => write!(f, "StoreLocal {}", index),
                Op::CallHelperFunction { data_loc } => {
                    let GrugFnData {
                        args_count: _,
                        locals_size: _,
                        location: _,
                        name,
                    } = unsafe { self.constants[*data_loc as usize].local_fn_data };
                    write!(f, "CallHelperFunction {}", name)
                }
                Op::CallGameFunction {
                    has_return: _,
                    data_loc,
                } => {
                    let HostFnData {
                        args_count: _,
                        generics,
                        ptr: _,
                        name,
                    } = unsafe { self.constants[*data_loc as usize].host_fn_data };
                    write!(
                        f,
                        "CallGameFunction {} generics: {}",
                        name,
                        TypeListDisplay(generics)
                    )
                }
            }?;
            // print labels:
            writeln!(f)?;
        }
        Ok(())
    }
}

pub struct Stack {
    values: Vec<Value>,
    stack_frames: Vec<(/* rbp */ usize, /* ip */ *const Op)>,
    rbp: usize,
}

impl Stack {
    pub fn new() -> Self {
        Self {
            values: Vec::with_capacity(1024),
            stack_frames: Vec::with_capacity(64),
            rbp: 0,
        }
    }

    pub fn reset(mut self) -> Self {
        self.values.clear();
        self.stack_frames.clear();
        self.rbp = 0;
        self
    }
}

export_backend! {BytecodeBackend::new()}
