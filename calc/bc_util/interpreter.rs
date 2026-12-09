//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::{collections::HashMap, io, rc::Rc};

use crate::bc_util::instructions::Variable;

use super::{
    instructions::{
        ArithOp, BuiltinFunction, ExprInstruction, Function, FunctionArgument, NamedExpr, Program,
        Register, StmtInstruction,
    },
    number::Number,
    output::OutputWriter,
};

#[derive(Debug)]
struct ErrorCall {
    function_name: char,
    line: usize,
    file: Rc<str>,
}

#[derive(Debug)]
pub struct ExecutionError {
    message: String,
    call_stack: Vec<ErrorCall>,
    /// The failed write to standard output this error stands for, if any.
    /// That is not a runtime error of the program, and the caller reports it
    /// as a write error instead.
    write_failure: Option<io::Error>,
}

impl ExecutionError {
    /// The failed write this error carries, if it is one.
    pub fn write_failure(&self) -> Option<&io::Error> {
        self.write_failure.as_ref()
    }

    fn add_call(mut self, function_name: char, line: usize, file: Rc<str>) -> Self {
        self.call_stack.push(ErrorCall {
            function_name,
            line,
            file,
        });
        self
    }

    fn global_source(mut self, line: usize, file: Rc<str>) -> Self {
        self.call_stack.push(ErrorCall {
            function_name: '\0',
            line,
            file,
        });
        self
    }
}

impl From<&'static str> for ExecutionError {
    fn from(message: &'static str) -> Self {
        Self {
            message: message.to_string(),
            call_stack: Vec::new(),
            write_failure: None,
        }
    }
}

impl From<io::Error> for ExecutionError {
    fn from(e: io::Error) -> Self {
        Self {
            message: format!("cannot write output: {}", plib::diag::io_error_text(&e)),
            call_stack: Vec::new(),
            write_failure: Some(e),
        }
    }
}

impl std::fmt::Display for ExecutionError {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        if self.call_stack.len() == 1 {
            let line = self.call_stack[0].line;
            let file = &self.call_stack[0].file;
            if file.is_empty() {
                return write!(f, "runtime error (line {line}): {}", self.message);
            }
            return write!(f, "runtime error ({file} - line {line}): {}", self.message);
        }

        // The caller ends the diagnostic with a newline, so the last line of
        // the trace has none of its own.
        write!(f, "runtime error: {}\ncall trace:", self.message)?;
        for call in &self.call_stack {
            let function_name = if call.function_name == '\0' {
                "<global scope>".to_string()
            } else {
                format!("'{}'", call.function_name)
            };
            if call.file.is_empty() {
                write!(f, "\n=> {function_name} at line {}", call.line)?;
            } else {
                write!(
                    f,
                    "\n=> {function_name} ({}) at line {}",
                    call.file, call.line
                )?;
            }
        }
        Ok(())
    }
}

pub type ExecutionResult<T> = Result<T, ExecutionError>;

// POSIX limit maxima. POSIX defines these as minimum-maxima; we use GNU bc's
// generous values so real programs are not rejected while pathological inputs
// can no longer drive unbounded allocation.
const BC_SCALE_MAX: u64 = i32::MAX as u64; // matches GNU bc (2147483647)
const BC_BASE_MAX: u64 = i32::MAX as u64; // obase upper bound, matches GNU bc
const BC_DIM_MAX: u64 = 16_777_216; // array elements, matches GNU bc (2^24)

/// Maximum depth of nested evaluation.
///
/// Expression evaluation and function calls recurse on the machine stack, so
/// without a limit a runaway bc recursion or a very long operator chain aborts
/// the process on a guard page instead of reporting an error. `bc.rs` runs the
/// interpreter on a stack sized so that this limit, and not the stack, is what
/// stops it. Unoptimized builds use far larger frames than release ones, so the
/// value is chosen to hold for both. A call costs a few levels, which leaves
/// room for bc recursion some thousands deep -- orders of magnitude beyond what
/// real programs use.
const MAX_EVAL_DEPTH: usize = 50_000;

type NameMap<T> = [T; 26];

/// A bc array.
///
/// Indices run to `BC_DIM_MAX`, and sparse use is a normal idiom, so elements
/// are stored only where they have been set: `a[16777214] = 1` should cost one
/// entry rather than sixteen million.
type Array = HashMap<usize, Number>;

fn name_index(name: char) -> usize {
    (name as u8 - b'a') as usize
}

fn contains_quit(stmt: &StmtInstruction) -> bool {
    match stmt {
        StmtInstruction::Quit => true,
        StmtInstruction::If { body, .. } => body.iter().any(contains_quit),
        StmtInstruction::While { body, .. } => body.iter().any(contains_quit),
        StmtInstruction::For { body, .. } => body.iter().any(contains_quit),
        _ => false,
    }
}

/// `expr` with any layers of grouping removed.
///
/// For a rule about the *shape* of a value -- "is this written as a single
/// digit" -- the parentheses around it are not part of the answer.
fn strip_parens(expr: &ExprInstruction) -> &ExprInstruction {
    let mut expr = expr;
    while let ExprInstruction::Paren(inner) = expr {
        expr = inner;
    }
    expr
}

fn should_print(expr: &ExprInstruction) -> bool {
    // assignments should not be printed:
    // https://pubs.opengroup.org/onlinepubs/9699919799/utilities/bc.html#tag_20_09_10
    !matches!(
        expr,
        ExprInstruction::Assignment { .. }
            | ExprInstruction::CompoundAssignment { .. }
            | ExprInstruction::SetRegister { .. }
    )
}

/// The global values a call displaced, to be put back when it returns.
///
/// POSIX (XCU bc, "on entry to a function, the old values of the names that
/// appear as parameters and as automatic variables shall be pushed onto a
/// Saved watermarks for one active function call on the interpreter's flat
/// dynamic-scoping save stacks (`saved_vars` and `saved_arrays`).
///
/// Storing saved caller bindings in flat stacks avoids heap allocations per
/// function call while preserving POSIX dynamic scoping ("On entry to a
/// function, the old values of the names that appear as parameters and as
/// automatic variables shall be pushed onto a stack").
#[derive(Clone, Copy)]
struct CallFrame {
    var_base: usize,
    arr_base: usize,
}

/// A storage location a named expression refers to: a variable, or one
/// element of an array, by name index.
#[derive(Clone, Copy)]
enum Slot {
    Variable(usize),
    Element(usize, usize),
}

/// A parameter's value, computed in the caller's scope before any binding is
/// installed.
enum Binding {
    Number(usize, Number),
    Array(usize, Array),
}

#[derive(Debug, PartialEq)]
enum ControlFlow {
    Return(Number),
    Quit,
    Break,
    None,
}

pub struct Interpreter {
    variables: NameMap<Number>,
    array_variables: NameMap<Array>,
    functions: NameMap<Option<Rc<Function>>>,
    call_frames: Vec<CallFrame>,
    saved_vars: Vec<(usize, Number)>,
    saved_arrays: Vec<(usize, Array)>,
    pending_bindings: Vec<Binding>,
    scale: u64,
    ibase: u64,
    obase: u64,
    has_quit: bool,
    instruction_counter: usize,
    depth: usize,
}

impl Default for Interpreter {
    fn default() -> Self {
        Self {
            variables: Default::default(),
            array_variables: Default::default(),
            functions: Default::default(),
            call_frames: Vec::new(),
            saved_vars: Vec::new(),
            saved_arrays: Vec::new(),
            pending_bindings: Vec::new(),
            scale: 0,
            ibase: 10,
            obase: 10,
            has_quit: false,
            instruction_counter: 0,
            depth: 0,
        }
    }
}

impl Interpreter {
    /// Evaluate an array subscript, checked against `BC_DIM_MAX`.
    fn array_index(
        &mut self,
        index: &ExprInstruction,
        out: &mut OutputWriter,
    ) -> ExecutionResult<usize> {
        let value = self.eval_expr(index, out)?;
        if value.is_negative() {
            return Err("array index cannot be negative".into());
        }
        let index = value.as_u64().ok_or("array index is too large")?;
        if index >= BC_DIM_MAX {
            return Err("array index out of bounds".into());
        }
        Ok(index as usize)
    }

    /// Evaluate the subscript of a named expression, if it has one, and say
    /// which storage location it names.
    fn resolve(&mut self, named: &NamedExpr, out: &mut OutputWriter) -> ExecutionResult<Slot> {
        match named {
            NamedExpr::VariableNumber(c) => Ok(Slot::Variable(name_index(*c))),
            NamedExpr::ArrayItem { name, index } => {
                let index = self.array_index(index, out)?;
                Ok(Slot::Element(name_index(*name), index))
            }
        }
    }

    /// The value in a slot. An element that was never assigned reads as
    /// zero, without being created.
    fn slot_value(&self, slot: Slot) -> Number {
        match slot {
            Slot::Variable(name) => self.variables[name].clone(),
            Slot::Element(name, index) => self.array_variables[name]
                .get(&index)
                .cloned()
                .unwrap_or_else(Number::zero),
        }
    }

    /// Borrow a slot for assignment, creating the element if it does not
    /// exist yet.
    fn slot_mut(&mut self, slot: Slot) -> &mut Number {
        match slot {
            Slot::Variable(name) => &mut self.variables[name],
            Slot::Element(name, index) => self.array_variables[name]
                .entry(index)
                .or_insert_with(Number::zero),
        }
    }

    /// Read a named expression.
    fn read_named(&mut self, named: &NamedExpr, out: &mut OutputWriter) -> ExecutionResult<Number> {
        let slot = self.resolve(named, out)?;
        Ok(self.slot_value(slot))
    }

    /// Borrow a named expression for assignment.
    fn write_named(
        &mut self,
        named: &NamedExpr,
        out: &mut OutputWriter,
    ) -> ExecutionResult<&mut Number> {
        let slot = self.resolve(named, out)?;
        Ok(self.slot_mut(slot))
    }

    /// `lhs op rhs`, with the scale rules of each operator.
    fn apply_arith(&self, op: ArithOp, lhs: Number, rhs: &Number) -> ExecutionResult<Number> {
        let result = match op {
            ArithOp::Add => Ok(lhs.add(rhs)),
            ArithOp::Sub => Ok(lhs.sub(rhs)),
            ArithOp::Mul => lhs.mul(rhs, self.scale),
            ArithOp::Div => lhs.div(rhs, self.scale),
            ArithOp::Mod => lhs.modulus(rhs, self.scale),
            ArithOp::Pow => lhs.pow(rhs, self.scale),
        };
        result.map_err(ExecutionError::from)
    }

    /// Evaluate both operands, left first, and combine them.
    fn eval_arith(
        &mut self,
        op: ArithOp,
        lhs: &ExprInstruction,
        rhs: &ExprInstruction,
        out: &mut OutputWriter,
    ) -> ExecutionResult<Number> {
        let lhs = self.eval_expr(lhs, out)?;
        let rhs = self.eval_expr(rhs, out)?;
        self.apply_arith(op, lhs, &rhs)
    }

    /// Put back the globals a call displaced.
    fn pop_call_frame(&mut self) {
        let Some(frame) = self.call_frames.pop() else {
            return;
        };
        // Restore in reverse (LIFO) order back to the frame's watermarks.
        while self.saved_vars.len() > frame.var_base {
            let (slot, value) = self.saved_vars.pop().expect("len > var_base");
            self.variables[slot] = value;
        }
        while self.saved_arrays.len() > frame.arr_base {
            let (slot, array) = self.saved_arrays.pop().expect("len > arr_base");
            self.array_variables[slot] = array;
        }
    }

    fn call_function(
        &mut self,
        name: char,
        args: &[FunctionArgument],
        out: &mut OutputWriter,
    ) -> ExecutionResult<Number> {
        self.depth += 1;
        if self.depth > MAX_EVAL_DEPTH {
            self.depth -= 1;
            return Err("evaluation nested too deeply".into());
        }
        let result = self.call_function_inner(name, args, out);
        self.depth -= 1;
        result
    }

    fn call_function_inner(
        &mut self,
        name: char,
        args: &[FunctionArgument],
        out: &mut OutputWriter,
    ) -> ExecutionResult<Number> {
        let saved_instruction_counter = self.instruction_counter;
        let Some(function) = self.functions[name_index(name)].clone() else {
            return Err("undefined function".into());
        };
        if args.len() != function.parameters.len() {
            return Err("wrong number of arguments".into());
        }

        // Evaluate every argument before binding any of them: the argument
        // expressions belong to the caller's scope, and a parameter's name may
        // be one a later argument reads.
        let bind_base = self.pending_bindings.len();
        for (arg, param) in args.iter().zip(function.parameters.iter()) {
            match (arg, param) {
                (FunctionArgument::Expr(expr), Variable::Number(name)) => {
                    match self.eval_expr(expr, out) {
                        Ok(value) => self
                            .pending_bindings
                            .push(Binding::Number(name_index(*name), value)),
                        Err(e) => {
                            self.pending_bindings.truncate(bind_base);
                            return Err(e);
                        }
                    }
                }
                (FunctionArgument::ArrayVariable(arg_name), Variable::Array(param_name)) => {
                    // Arrays are passed by value, taken from whatever the name
                    // is bound to now -- which may be a caller's local.
                    let array = self.array_variables[name_index(*arg_name)].clone();
                    self.pending_bindings
                        .push(Binding::Array(name_index(*param_name), array));
                }
                _ => {
                    self.pending_bindings.truncate(bind_base);
                    return Err("argument does not match parameter".into());
                }
            }
        }
        // set the instruction counter to 0 only after the arguments have been processed.
        // this way errors in the argument expression will be reported at the call site
        self.instruction_counter = 0;

        let call_frame = CallFrame {
            var_base: self.saved_vars.len(),
            arr_base: self.saved_arrays.len(),
        };
        for binding in self.pending_bindings.drain(bind_base..) {
            match binding {
                Binding::Number(slot, value) => {
                    let old = std::mem::replace(&mut self.variables[slot], value);
                    self.saved_vars.push((slot, old));
                }
                Binding::Array(slot, array) => {
                    let old = std::mem::replace(&mut self.array_variables[slot], array);
                    self.saved_arrays.push((slot, old));
                }
            }
        }
        for local in function.locals.iter() {
            match local {
                Variable::Number(name) => {
                    let slot = name_index(*name);
                    let old = std::mem::take(&mut self.variables[slot]);
                    self.saved_vars.push((slot, old));
                }
                Variable::Array(name) => {
                    let slot = name_index(*name);
                    let old = std::mem::take(&mut self.array_variables[slot]);
                    self.saved_arrays.push((slot, old));
                }
            }
        }

        self.call_frames.push(call_frame);
        for stmt in function.body.iter() {
            let evaluated_statement = self.eval_stmt(stmt, out).map_err(|e| {
                e.add_call(
                    function.name,
                    function.source_locations[self.instruction_counter],
                    function.file.clone(),
                )
            });
            match evaluated_statement {
                Err(e) => {
                    self.pop_call_frame();
                    self.instruction_counter = saved_instruction_counter;
                    return Err(e);
                }
                Ok(ControlFlow::Return(value)) => {
                    self.pop_call_frame();
                    self.instruction_counter = saved_instruction_counter;
                    return Ok(value);
                }
                Ok(ControlFlow::Quit) => {
                    // A quit reached at runtime inside a function body. The
                    // static contains_quit check normally stops execution when
                    // the definition is read, so this is defensive: stop
                    // gracefully rather than crashing.
                    self.has_quit = true;
                    self.pop_call_frame();
                    self.instruction_counter = saved_instruction_counter;
                    return Ok(Number::zero());
                }
                Ok(ControlFlow::Break) => {
                    // A break not bound to a loop ends the function harmlessly.
                    self.pop_call_frame();
                    self.instruction_counter = saved_instruction_counter;
                    return Ok(Number::zero());
                }
                _ => {}
            }
        }
        self.pop_call_frame();
        self.instruction_counter = saved_instruction_counter;
        // from the POSIX standard:
        // > the value of the function shall be the value of the expression
        // > in the parentheses of the return statement or shall be zero
        // > if no expression is provided or if there is no return statement
        Ok(Number::zero())
    }

    fn register_value(&self, register: Register) -> u64 {
        match register {
            Register::Scale => self.scale,
            Register::IBase => self.ibase,
            Register::OBase => self.obase,
        }
    }

    /// Assign to a register, enforcing the bounds POSIX places on each.
    fn set_register(&mut self, register: Register, value: &Number) -> ExecutionResult<()> {
        // A value that does not fit in a u64 is reported as too large; a
        // negative one is out of range in the other direction, and saying
        // "too large" about it is simply wrong.
        if value.is_negative() {
            return Err(match register {
                Register::Scale => "scale cannot be negative",
                Register::IBase => "ibase must be between 2 and 16",
                Register::OBase => "obase must be greater than 1",
            }
            .into());
        }
        match register {
            Register::Scale => {
                let new_scale = value
                    .as_u64()
                    .ok_or("the value assigned to scale is too large")?;
                if new_scale > BC_SCALE_MAX {
                    return Err("scale is too large".into());
                }
                self.scale = new_scale;
            }
            Register::IBase => {
                let new_ibase = value
                    .as_u64()
                    .filter(|base| (2..=16).contains(base))
                    .ok_or("ibase must be between 2 and 16")?;
                self.ibase = new_ibase;
            }
            Register::OBase => {
                let new_obase = value
                    .as_u64()
                    .ok_or("value assigned to obase is too large")?;
                if new_obase < 2 {
                    return Err("obase must be greater than 1".into());
                }
                if new_obase > BC_BASE_MAX {
                    return Err("obase is too large".into());
                }
                self.obase = new_obase;
            }
        }
        Ok(())
    }

    /// `register++` and `register--`, yielding the new value for the prefix
    /// form and the old one for the postfix form.
    fn step_register(
        &mut self,
        register: Register,
        by: i64,
        prefix: bool,
    ) -> ExecutionResult<Number> {
        let old = self.register_value(register);
        let mut new = Number::from(old);
        if by >= 0 {
            new.inc();
        } else {
            new.dec();
        }
        self.set_register(register, &new)?;
        Ok(if prefix { new } else { Number::from(old) })
    }

    fn eval_expr(
        &mut self,
        expr: &ExprInstruction,
        out: &mut OutputWriter,
    ) -> ExecutionResult<Number> {
        self.depth += 1;
        if self.depth > MAX_EVAL_DEPTH {
            self.depth -= 1;
            return Err("evaluation nested too deeply".into());
        }
        let result = self.eval_expr_inner(expr, out);
        self.depth -= 1;
        result
    }

    fn eval_expr_inner(
        &mut self,
        expr: &ExprInstruction,
        out: &mut OutputWriter,
    ) -> ExecutionResult<Number> {
        match expr {
            ExprInstruction::Number(x) => {
                Number::parse(x, self.ibase).map_err(ExecutionError::from)
            }
            // Grouping changes no value; it only changes whether the statement
            // writes one, which `should_print` reads off the outermost node.
            ExprInstruction::Paren(inner) => self.eval_expr(inner, out),
            ExprInstruction::GetRegister(reg) => match reg {
                Register::Scale => Ok(self.scale.into()),
                Register::IBase => Ok(self.ibase.into()),
                Register::OBase => Ok(self.obase.into()),
            },
            ExprInstruction::Named(named) => self.read_named(named, out),
            ExprInstruction::Builtin { function, arg } => match function {
                BuiltinFunction::Length => Ok(self.eval_expr(arg, out)?.length().into()),
                BuiltinFunction::Sqrt => self
                    .eval_expr(arg, out)?
                    .sqrt(self.scale)
                    .map_err(ExecutionError::from),
                BuiltinFunction::Scale => Ok(self.eval_expr(arg, out)?.scale().into()),
            },
            ExprInstruction::PreIncrement(named) => {
                let value = self.write_named(named, out)?;
                value.inc();
                Ok(value.clone())
            }
            ExprInstruction::PreDecrement(named) => {
                let value = self.write_named(named, out)?;
                value.dec();
                Ok(value.clone())
            }
            ExprInstruction::PostIncrement(named) => {
                let value = self.write_named(named, out)?;
                let result = value.clone();
                value.inc();
                Ok(result)
            }
            ExprInstruction::PostDecrement(named) => {
                let value = self.write_named(named, out)?;
                let result = value.clone();
                value.dec();
                Ok(result)
            }
            ExprInstruction::Call { name, args } => {
                let ic = self.instruction_counter;
                self.instruction_counter = 0;
                let call_result = self.call_function(*name, args, out);
                self.instruction_counter = ic;
                call_result
            }
            ExprInstruction::Assignment { named, value } => {
                // The element is chosen before the value runs, as GNU bc
                // does and as a compound assignment does.
                let slot = self.resolve(named, out)?;
                let value = self.eval_expr(value, out)?;
                self.slot_mut(slot).clone_from(&value);
                Ok(value)
            }
            ExprInstruction::CompoundAssignment { named, op, value } => {
                // The target is resolved, and its subscript evaluated, once,
                // and read before the right side runs, as GNU bc does.
                let slot = self.resolve(named, out)?;
                let current = self.slot_value(slot);
                let value = self.eval_expr(value, out)?;
                let result = self.apply_arith(*op, current, &value)?;
                self.slot_mut(slot).clone_from(&result);
                Ok(result)
            }
            ExprInstruction::SetRegister { register, value } => {
                // if the value is a single digit it has to be interpreted
                // as an hexadecimal number, regardless of the value of ibase
                //
                // Parentheses do not change that: GNU reads `obase = (A)` the
                // same as `obase = A`, so the grouping is looked through here.
                // It is only the *statement's* main operator that grouping
                // affects, which is `should_print`'s business, not this.
                let value = match strip_parens(value) {
                    ExprInstruction::Number(n) if n.len() == 1 => {
                        // this cannot fail because the parser ensures that
                        // the value is a valid hexadecimal number
                        Number::parse(n, 16).unwrap()
                    }
                    _ => self.eval_expr(value, out)?,
                };

                self.set_register(*register, &value)?;
                Ok(value)
            }
            ExprInstruction::IncrementRegister { register, prefix } => {
                self.step_register(*register, 1, *prefix)
            }
            ExprInstruction::DecrementRegister { register, prefix } => {
                self.step_register(*register, -1, *prefix)
            }
            ExprInstruction::UnaryMinus(expr) => Ok(self.eval_expr(expr, out)?.negate()),
            ExprInstruction::Add(lhs, rhs) => self.eval_arith(ArithOp::Add, lhs, rhs, out),
            ExprInstruction::Sub(lhs, rhs) => self.eval_arith(ArithOp::Sub, lhs, rhs, out),
            ExprInstruction::Mul(lhs, rhs) => self.eval_arith(ArithOp::Mul, lhs, rhs, out),
            ExprInstruction::Div(lhs, rhs) => self.eval_arith(ArithOp::Div, lhs, rhs, out),
            ExprInstruction::Mod(lhs, rhs) => self.eval_arith(ArithOp::Mod, lhs, rhs, out),
            ExprInstruction::Pow(lhs, rhs) => self.eval_arith(ArithOp::Pow, lhs, rhs, out),
            ExprInstruction::Relation { op, lhs, rhs } => {
                let lhs = self.eval_expr(lhs, out)?;
                let rhs = self.eval_expr(rhs, out)?;
                Ok(Number::from(u64::from(op.holds(lhs.cmp(&rhs)))))
            }
        }
    }

    /// A condition holds when its value is nonzero; a relational expression is
    /// valued 1 or 0, so it holds exactly when the relation does.
    fn eval_condition(
        &mut self,
        condition: &ExprInstruction,
        out: &mut OutputWriter,
    ) -> ExecutionResult<bool> {
        Ok(!self.eval_expr(condition, out)?.is_zero())
    }

    fn eval_stmt(
        &mut self,
        stmt: &StmtInstruction,
        out: &mut OutputWriter,
    ) -> ExecutionResult<ControlFlow> {
        let instruction_counter_start = self.instruction_counter;
        let mut stmt_instruction_count = 1;
        match stmt {
            StmtInstruction::Break => {
                return Ok(ControlFlow::Break);
            }
            StmtInstruction::Quit => {
                return Ok(ControlFlow::Quit);
            }
            StmtInstruction::Return => {
                return Ok(ControlFlow::Return(Number::zero()));
            }
            StmtInstruction::ReturnExpr(expr) => {
                let value = self.eval_expr(expr, out)?;
                return Ok(ControlFlow::Return(value));
            }
            StmtInstruction::If {
                condition,
                instruction_count,
                body,
            } => {
                stmt_instruction_count = *instruction_count + 1;
                if self.eval_condition(condition, out)? {
                    // count the condition
                    self.instruction_counter += 1;
                    for stmt in body {
                        let control_flow = self.eval_stmt(stmt, out)?;
                        // any control flow instruction in the body of the
                        // if needs to be handled by the caller
                        if control_flow != ControlFlow::None {
                            return Ok(control_flow);
                        }
                    }
                }
            }
            StmtInstruction::While {
                condition,
                instruction_count,
                body,
            } => {
                stmt_instruction_count = *instruction_count + 1;
                'while_loop: while self.eval_condition(condition, out)? {
                    // count the condition
                    self.instruction_counter += 1;
                    for stmt in body {
                        let control_flow = self.eval_stmt(stmt, out)?;
                        if control_flow == ControlFlow::Break {
                            break 'while_loop;
                        }
                        if control_flow != ControlFlow::None {
                            // we either hit a return or quit
                            // so we need to pass that up the stack
                            return Ok(control_flow);
                        }
                    }
                    // reset the instruction counter to the start of the loop
                    self.instruction_counter = instruction_counter_start;
                }
            }
            StmtInstruction::For {
                init,
                condition,
                update,
                instruction_count,
                body,
            } => {
                stmt_instruction_count = *instruction_count + 1;
                self.eval_expr(init, out)?;
                'for_loop: while self.eval_condition(condition, out)? {
                    // count init condition and update
                    self.instruction_counter += 1;
                    for stmt in body {
                        let control_flow = self.eval_stmt(stmt, out)?;
                        if control_flow == ControlFlow::Break {
                            break 'for_loop;
                        }
                        if control_flow != ControlFlow::None {
                            return Ok(control_flow);
                        }
                    }
                    // reset the instruction counter to the start of the loop
                    self.instruction_counter = instruction_counter_start;
                    self.eval_expr(update, out)?;
                }
            }
            StmtInstruction::String(s) => out.write_text(s)?,
            StmtInstruction::Expr(expr) => {
                let value = self.eval_expr(expr, out)?;
                if should_print(expr) {
                    out.write_text(&value.to_string(self.obase))?;
                    out.write_text("\n")?;
                }
            }
            StmtInstruction::DefineFunction { .. } => {
                // the language grammar ensures that this is never reached
                panic!("function definition outside of the global scope")
            }
        }
        self.instruction_counter = instruction_counter_start + stmt_instruction_count;
        Ok(ControlFlow::None)
    }

    pub fn exec(&mut self, program: Program, out: &mut OutputWriter) -> ExecutionResult<()> {
        // POSIX: quit stops bc "at the point where the statement occurs in
        // the input". A runtime error before that point abandons the rest of
        // the item, but the quit has still been read.
        let reads_quit = program.instructions.iter().any(|stmt| match stmt {
            StmtInstruction::DefineFunction { function, .. } => {
                function.body.iter().any(contains_quit)
            }
            stmt => contains_quit(stmt),
        });
        let result = self.exec_items(program, out);
        if result.is_err() && reads_quit {
            self.has_quit = true;
        }
        result
    }

    fn exec_items(&mut self, program: Program, out: &mut OutputWriter) -> ExecutionResult<()> {
        self.instruction_counter = 0;
        for stmt in program.instructions {
            if let StmtInstruction::DefineFunction { name, function } = stmt {
                // we handle this here because we need to store the function.
                // doing it in eval_stmt would not work because we would need
                // to clone from the reference. Since functions can only be
                // defined in the global scope, this is valid.

                // first we need to check if the definition contains quit,
                // in which case we need to stop execution
                if function.body.iter().any(contains_quit) {
                    self.has_quit = true;
                    return Ok(());
                }

                self.functions[name_index(name)] = Some(Rc::new(function));
            } else {
                // POSIX: `quit` stops execution at the point where it occurs in
                // the input, even inside an `if`, `for`, `while`, or compound
                // statement. Check before evaluating so constructs like
                // `while (1) { if (0) quit }` terminate immediately instead of
                // executing the enclosing statement.
                if contains_quit(&stmt) {
                    self.has_quit = true;
                    return Ok(());
                }
                let control_flow = self.eval_stmt(&stmt, out).map_err(|e| {
                    e.global_source(
                        program.source_locations[self.instruction_counter],
                        program.file.clone(),
                    )
                })?;
                match control_flow {
                    // both of these should have been handled earlier
                    // by the parser
                    ControlFlow::Return(_) => {
                        panic!("return outside of function");
                    }
                    ControlFlow::Break => {
                        panic!("break outside of loop");
                    }
                    _ => {}
                }
                if self.has_quit {
                    return Ok(());
                }
            }
        }
        Ok(())
    }

    pub fn has_quit(&self) -> bool {
        self.has_quit
    }
}

#[cfg(test)]
impl Interpreter {
    /// Run a program, collecting its output for tests that assert on it.
    fn exec_to_string(&mut self, program: Program) -> ExecutionResult<String> {
        let mut buffer = Vec::new();
        {
            let mut out = OutputWriter::new(&mut buffer);
            self.exec(program, &mut out)?;
        }
        Ok(String::from_utf8(buffer).expect("bc output is UTF-8"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::bc_util::instructions::RelOp;

    #[test]
    fn test_print_number() {
        let mut interpreter = Interpreter::default();
        // ```
        // 5
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::Expr(ExprInstruction::Number(
                    "5".to_string(),
                ))]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn print_uninitialized_variable() {
        let mut interpreter = Interpreter::default();
        // ```
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::Expr(ExprInstruction::Named(
                    NamedExpr::VariableNumber('a'),
                ))]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n");
    }

    #[test]
    fn test_call_builtin_scale() {
        let mut interpreter = Interpreter::default();
        // ```
        // scale(5)
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::Expr(ExprInstruction::Builtin {
                    function: BuiltinFunction::Scale,
                    arg: Box::new(ExprInstruction::Number("5".to_string())),
                })]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n");
    }

    #[test]
    fn test_call_builtin_sqrt() {
        let mut interpreter = Interpreter::default();
        // ```
        // sqrt(25)
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::Expr(ExprInstruction::Builtin {
                    function: BuiltinFunction::Sqrt,
                    arg: Box::new(ExprInstruction::Number("25".to_string())),
                })]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn test_call_builtin_legth() {
        let mut interpreter = Interpreter::default();
        // ```
        // length(5)
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::Expr(ExprInstruction::Builtin {
                    function: BuiltinFunction::Length,
                    arg: Box::new(ExprInstruction::Number("5".to_string())),
                })]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "1\n");
    }

    #[test]
    fn test_preincrement() {
        let mut interpreter = Interpreter::default();
        // ```
        // ++a
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::PreIncrement(
                        NamedExpr::VariableNumber('a'),
                    )),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "1\n1\n");
    }

    #[test]
    fn test_predecrement() {
        let mut interpreter = Interpreter::default();
        // ```
        // --a
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::PreDecrement(
                        NamedExpr::VariableNumber('a'),
                    )),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "-1\n-1\n");
    }

    #[test]
    fn test_postincrement() {
        let mut interpreter = Interpreter::default();
        // ```
        // a++
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::PostIncrement(
                        NamedExpr::VariableNumber('a'),
                    )),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n1\n");
    }

    #[test]
    fn test_postdecrement() {
        let mut interpreter = Interpreter::default();
        // ```
        // a--
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::PostDecrement(
                        NamedExpr::VariableNumber('a'),
                    )),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n-1\n");
    }

    #[test]
    fn test_function_call() {
        let mut interpreter = Interpreter::default();
        // ```
        // f() {
        // 5
        // }
        // f()
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            body: [StmtInstruction::Expr(ExprInstruction::Number(
                                "5".to_string(),
                            ))]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![],
                    }),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n0\n");
    }

    #[test]
    fn test_assignment() {
        let mut interpreter = Interpreter::default();
        // ```
        // a = 5
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::Assignment {
                        named: NamedExpr::VariableNumber('a'),
                        value: Box::new(ExprInstruction::Number("5".to_string())),
                    }),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn test_quit() {
        let mut interpreter = Interpreter::default();
        // ```
        // quit
        // ```
        let output = interpreter
            .exec_to_string(vec![StmtInstruction::Quit].into())
            .unwrap();
        assert_eq!(output, "");
        assert!(interpreter.has_quit());
    }

    #[test]
    fn test_break_out_of_loop() {
        let mut interpreter = Interpreter::default();
        // ```
        // while (1) { break; 1 }
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::While {
                    condition: ExprInstruction::Number("1".to_string()),
                    instruction_count: 2,
                    body: vec![
                        StmtInstruction::Break,
                        StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                    ],
                }]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "");
    }

    #[test]
    fn test_call_function_without_return() {
        let mut interpreter = Interpreter::default();
        // ```
        // f() {
        // }
        // f()
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![],
                    }),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n");
    }

    #[test]
    fn test_call_function_with_return_expression() {
        let mut interpreter = Interpreter::default();
        // ```
        // f() {
        //   return(5)
        // }
        // f()
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            body: [StmtInstruction::ReturnExpr(ExprInstruction::Number(
                                "5".to_string(),
                            ))]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![],
                    }),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn test_if_true_branch() {
        let mut interpreter = Interpreter::default();
        // ```
        // if (1) {
        //   5
        // }
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::If {
                    condition: ExprInstruction::Number("1".to_string()),
                    instruction_count: 1,
                    body: vec![StmtInstruction::Expr(ExprInstruction::Number(
                        "5".to_string(),
                    ))],
                }]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn test_if_false_branch() {
        let mut interpreter = Interpreter::default();
        // ```
        // if (0) {
        //   5
        // }
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::If {
                    condition: ExprInstruction::Number("0".to_string()),
                    instruction_count: 1,
                    body: vec![StmtInstruction::Expr(ExprInstruction::Number(
                        "5".to_string(),
                    ))],
                }]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "");
    }

    #[test]
    fn test_assignment_does_not_print() {
        let mut interpreter = Interpreter::default();
        // ```
        // a = 5
        // ```
        let output = interpreter
            .exec_to_string(
                vec![StmtInstruction::Expr(ExprInstruction::Assignment {
                    named: NamedExpr::VariableNumber('a'),
                    value: Box::new(ExprInstruction::Number("5".to_string())),
                })]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "");
    }

    #[test]
    fn test_assign_to_array() {
        let mut interpreter = Interpreter::default();
        // ```
        // a[0] = 5
        // a[0]
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::Assignment {
                        named: NamedExpr::ArrayItem {
                            name: 'a',
                            index: Box::new(ExprInstruction::Number("0".to_string())),
                        },
                        value: Box::new(ExprInstruction::Number("5".to_string())),
                    }),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::ArrayItem {
                        name: 'a',
                        index: Box::new(ExprInstruction::Number("0".to_string())),
                    })),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn test_exit_after_quit_in_function_definition() {
        let mut interpreter = Interpreter::default();
        // ```
        // f() {
        //   quit
        // }
        // 1
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            body: [StmtInstruction::Quit].into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "");
        assert!(interpreter.has_quit());
    }

    #[test]
    fn test_exit_after_quit_in_unexecuted_if() {
        let mut interpreter = Interpreter::default();
        // ```
        // if (0) {
        //   1
        //   quit
        // }
        // 1
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::If {
                        condition: ExprInstruction::Number("0".to_string()),
                        instruction_count: 2,
                        body: vec![
                            StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                            StmtInstruction::Quit,
                        ],
                    },
                    StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "");
        assert!(interpreter.has_quit());
    }

    #[test]
    fn test_exit_after_quit_in_unexecuted_while() {
        let mut interpreter = Interpreter::default();
        // ```
        // while (0) {
        //   2
        //   quit
        // }
        // 1
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::While {
                        condition: ExprInstruction::Number("0".to_string()),
                        instruction_count: 2,
                        body: vec![
                            StmtInstruction::Expr(ExprInstruction::Number("2".to_string())),
                            StmtInstruction::Quit,
                        ],
                    },
                    StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "");
        assert!(interpreter.has_quit());
    }

    #[test]
    fn test_assign_to_function_local_does_not_change_global() {
        let mut interpreter = Interpreter::default();
        // ```
        // f() {
        //   auto a;
        //   a = 5
        // }
        // f()
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            locals: [Variable::Number('a')].into(),
                            body: [StmtInstruction::Expr(ExprInstruction::Assignment {
                                named: NamedExpr::VariableNumber('a'),
                                value: Box::new(ExprInstruction::Number("5".to_string())),
                            })]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![],
                    }),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n0\n");
    }

    #[test]
    fn test_assign_to_function_parameter_does_not_change_global() {
        let mut interpreter = Interpreter::default();
        // ```
        // f(a) {
        //   a = 5
        // }
        // a = 1
        // f(a)
        // a
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            parameters: [Variable::Number('a')].into(),
                            body: [StmtInstruction::Expr(ExprInstruction::Assignment {
                                named: NamedExpr::VariableNumber('a'),
                                value: Box::new(ExprInstruction::Number("5".to_string())),
                            })]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Assignment {
                        named: NamedExpr::VariableNumber('a'),
                        value: Box::new(ExprInstruction::Number("1".to_string())),
                    }),
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![FunctionArgument::Expr(ExprInstruction::Named(
                            NamedExpr::VariableNumber('a'),
                        ))],
                    }),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "0\n1\n");
    }

    #[test]
    fn test_standard_parameter_passing() {
        let mut interpreter = Interpreter::default();
        // ```
        // define f(a) {
        //   return(a)
        // }
        // f(5)
        //```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            parameters: [Variable::Number('a')].into(),
                            body: [StmtInstruction::ReturnExpr(ExprInstruction::Named(
                                NamedExpr::VariableNumber('a'),
                            ))]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![FunctionArgument::Expr(ExprInstruction::Number(
                            "5".to_string(),
                        ))],
                    }),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "5\n");
    }

    #[test]
    fn test_pass_arrays_by_value() {
        let mut interpreter = Interpreter::default();
        // ```
        // define f(a) {
        //   a[0]
        //   a[0] = 5
        // }
        // a[0] = 1
        // f(a)
        // a[0]
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            parameters: [Variable::Array('a')].into(),
                            body: [
                                StmtInstruction::Expr(ExprInstruction::Named(
                                    NamedExpr::ArrayItem {
                                        name: 'a',
                                        index: Box::new(ExprInstruction::Number("0".to_string())),
                                    },
                                )),
                                StmtInstruction::Expr(ExprInstruction::Assignment {
                                    named: NamedExpr::ArrayItem {
                                        name: 'a',
                                        index: Box::new(ExprInstruction::Number("0".to_string())),
                                    },
                                    value: Box::new(ExprInstruction::Number("5".to_string())),
                                }),
                            ]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Assignment {
                        named: NamedExpr::ArrayItem {
                            name: 'a',
                            index: Box::new(ExprInstruction::Number("0".to_string())),
                        },
                        value: Box::new(ExprInstruction::Number("1".to_string())),
                    }),
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![FunctionArgument::ArrayVariable('a')],
                    }),
                    StmtInstruction::Expr(ExprInstruction::Named(NamedExpr::ArrayItem {
                        name: 'a',
                        index: Box::new(ExprInstruction::Number("0".to_string())),
                    })),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "1\n0\n1\n");
    }

    #[test]
    fn test_assignment_of_a_single_value_to_base_register_is_hexadecimal() {
        let mut interpreter = Interpreter::default();
        // ```
        // obase = F
        // obase
        // ```
        let output = interpreter
            .exec_to_string(
                vec![
                    StmtInstruction::Expr(ExprInstruction::SetRegister {
                        register: Register::OBase,
                        value: Box::new(ExprInstruction::Number("F".to_string())),
                    }),
                    StmtInstruction::Expr(ExprInstruction::GetRegister(Register::OBase)),
                ]
                .into(),
            )
            .unwrap();
        assert_eq!(output, "10\n");
    }

    #[test]
    fn test_call_undefined_function_is_error() {
        let mut interpreter = Interpreter::default();
        // ```
        // f()
        // ```
        let output = interpreter.exec_to_string(Program {
            instructions: vec![StmtInstruction::Expr(ExprInstruction::Call {
                name: 'f',
                args: vec![],
            })],
            source_locations: vec![1],
            file: "".into(),
        });
        assert!(output.is_err());
    }

    #[test]
    fn test_error_inside_while_loop_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // i = 1
        // while (i > - 1) {
        //   1
        //   1 / i
        //   --i
        // }
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::Expr(ExprInstruction::Assignment {
                        named: NamedExpr::VariableNumber('i'),
                        value: Box::new(ExprInstruction::Number("1".to_string())),
                    }),
                    StmtInstruction::While {
                        condition: ExprInstruction::Relation {
                            op: RelOp::Gt,
                            lhs: Box::new(ExprInstruction::Named(NamedExpr::VariableNumber('i'))),
                            rhs: Box::new(ExprInstruction::UnaryMinus(Box::new(
                                ExprInstruction::Number("1".to_string()),
                            ))),
                        },
                        instruction_count: 3,
                        body: vec![
                            StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Div(
                                Box::new(ExprInstruction::Number("1".to_string())),
                                Box::new(ExprInstruction::Named(NamedExpr::VariableNumber('i'))),
                            )),
                            StmtInstruction::Expr(ExprInstruction::PreDecrement(
                                NamedExpr::VariableNumber('i'),
                            )),
                        ],
                    },
                ],
                source_locations: vec![1, 2, 3, 4, 5],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 4);
    }

    #[test]
    fn test_error_after_executed_while_loop_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // i = 0
        // while (i < 10) {
        //   ++i
        // }
        // 1 ^ 2.2
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::Expr(ExprInstruction::Assignment {
                        named: NamedExpr::VariableNumber('i'),
                        value: Box::new(ExprInstruction::Number("0".to_string())),
                    }),
                    StmtInstruction::While {
                        condition: ExprInstruction::Relation {
                            op: RelOp::Lt,
                            lhs: Box::new(ExprInstruction::Named(NamedExpr::VariableNumber('i'))),
                            rhs: Box::new(ExprInstruction::Number("10".to_string())),
                        },
                        instruction_count: 1,
                        body: vec![StmtInstruction::Expr(ExprInstruction::PreIncrement(
                            NamedExpr::VariableNumber('i'),
                        ))],
                    },
                    StmtInstruction::Expr(ExprInstruction::Pow(
                        Box::new(ExprInstruction::Number("1".to_string())),
                        Box::new(ExprInstruction::Number("2.2".to_string())),
                    )),
                ],
                source_locations: vec![1, 2, 3, 4],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 4);
    }

    #[test]
    fn test_err_after_unexecuted_while_loop_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // while(0) {
        //   1
        //   2
        //   3
        //   4
        // }
        // 1 ^ 2.2
        //```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::While {
                        condition: ExprInstruction::Number("0".to_string()),
                        instruction_count: 4,
                        body: vec![
                            StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("2".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("3".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("4".to_string())),
                        ],
                    },
                    StmtInstruction::Expr(ExprInstruction::Pow(
                        Box::new(ExprInstruction::Number("1".to_string())),
                        Box::new(ExprInstruction::Number("2.2".to_string())),
                    )),
                ],
                source_locations: vec![1, 2, 3, 4, 5, 6],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 6);
    }

    #[test]
    fn test_error_inside_for_loop_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // for (a = 0; a > -1; --a) {
        //   1
        //   1 / a
        //   2
        // }
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![StmtInstruction::For {
                    init: ExprInstruction::Assignment {
                        named: NamedExpr::VariableNumber('a'),
                        value: Box::new(ExprInstruction::Number("0".to_string())),
                    },
                    condition: ExprInstruction::Relation {
                        op: RelOp::Gt,
                        lhs: Box::new(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                        rhs: Box::new(ExprInstruction::UnaryMinus(Box::new(
                            ExprInstruction::Number("1".to_string()),
                        ))),
                    },
                    update: ExprInstruction::PreDecrement(NamedExpr::VariableNumber('a')),
                    instruction_count: 3,
                    body: vec![
                        StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                        StmtInstruction::Expr(ExprInstruction::Div(
                            Box::new(ExprInstruction::Number("1".to_string())),
                            Box::new(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                        )),
                        StmtInstruction::Expr(ExprInstruction::Number("2".to_string())),
                    ],
                }],
                source_locations: vec![1, 2, 3, 4, 5],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 3);
    }

    #[test]
    fn test_error_after_executed_for_loop_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // for (a = 0; a < 5; a++) {
        //   1
        // }
        // 1 ^ 2.2
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::For {
                        init: ExprInstruction::Assignment {
                            named: NamedExpr::VariableNumber('a'),
                            value: Box::new(ExprInstruction::Number("0".to_string())),
                        },
                        condition: ExprInstruction::Relation {
                            op: RelOp::Lt,
                            lhs: Box::new(ExprInstruction::Named(NamedExpr::VariableNumber('a'))),
                            rhs: Box::new(ExprInstruction::Number("5".to_string())),
                        },
                        update: ExprInstruction::PostIncrement(NamedExpr::VariableNumber('a')),
                        instruction_count: 1,
                        body: vec![StmtInstruction::Expr(ExprInstruction::Number(
                            "1".to_string(),
                        ))],
                    },
                    StmtInstruction::Expr(ExprInstruction::Pow(
                        Box::new(ExprInstruction::Number("1".to_string())),
                        Box::new(ExprInstruction::Number("2.2".to_string())),
                    )),
                ],
                source_locations: vec![1, 2, 4],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 4);
    }

    #[test]
    fn test_error_after_unexecuted_for_loop_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // for (a = 0; 0; a++) {
        //   1
        //   2
        //   3
        //   4
        // }
        // 1 ^ 2.2
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::For {
                        init: ExprInstruction::Assignment {
                            named: NamedExpr::VariableNumber('a'),
                            value: Box::new(ExprInstruction::Number("0".to_string())),
                        },
                        condition: ExprInstruction::Number("0".to_string()),
                        update: ExprInstruction::PostIncrement(NamedExpr::VariableNumber('a')),
                        instruction_count: 4,
                        body: vec![
                            StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("2".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("3".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("4".to_string())),
                        ],
                    },
                    StmtInstruction::Expr(ExprInstruction::Pow(
                        Box::new(ExprInstruction::Number("1".to_string())),
                        Box::new(ExprInstruction::Number("2.2".to_string())),
                    )),
                ],
                source_locations: vec![1, 2, 3, 4, 5, 7],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 7);
    }

    #[test]
    fn test_error_inside_if_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // if (1) {
        //   1
        //   1 / 0
        // }
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![StmtInstruction::If {
                    condition: ExprInstruction::Number("1".to_string()),
                    instruction_count: 2,
                    body: vec![
                        StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                        StmtInstruction::Expr(ExprInstruction::Div(
                            Box::new(ExprInstruction::Number("1".to_string())),
                            Box::new(ExprInstruction::Number("0".to_string())),
                        )),
                    ],
                }],
                source_locations: vec![1, 2, 3],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 3);
    }

    #[test]
    fn test_error_after_executed_if_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // if (1) {
        //   1
        // }
        // 1 ^ 2.2
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::If {
                        condition: ExprInstruction::Number("1".to_string()),
                        instruction_count: 1,
                        body: vec![StmtInstruction::Expr(ExprInstruction::Number(
                            "1".to_string(),
                        ))],
                    },
                    StmtInstruction::Expr(ExprInstruction::Pow(
                        Box::new(ExprInstruction::Number("1".to_string())),
                        Box::new(ExprInstruction::Number("2.2".to_string())),
                    )),
                ],
                source_locations: vec![1, 2, 3],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 3);
    }

    #[test]
    fn test_error_after_unexecuted_if_reports_correct_line() {
        let mut interpreter = Interpreter::default();
        // ```
        // if (0) {
        //   1
        //   2
        //   3
        //   4
        // }
        // 1 ^ 2.2
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::If {
                        condition: ExprInstruction::Number("0".to_string()),
                        instruction_count: 4,
                        body: vec![
                            StmtInstruction::Expr(ExprInstruction::Number("1".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("2".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("3".to_string())),
                            StmtInstruction::Expr(ExprInstruction::Number("4".to_string())),
                        ],
                    },
                    StmtInstruction::Expr(ExprInstruction::Pow(
                        Box::new(ExprInstruction::Number("1".to_string())),
                        Box::new(ExprInstruction::Number("2.2".to_string())),
                    )),
                ],
                source_locations: vec![1, 2, 3, 4, 5, 7],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 7);
    }

    #[test]
    fn test_function_call_errors_report_correct_lines() {
        let mut interpreter = Interpreter::default();
        // ```
        // f() {
        //   1 ^ 2.2
        // }
        // f()
        // ```
        let err = interpreter
            .exec_to_string(Program {
                instructions: vec![
                    StmtInstruction::DefineFunction {
                        name: 'f',
                        function: Function {
                            name: 'f',
                            source_locations: [2].into(),
                            body: [StmtInstruction::Expr(ExprInstruction::Pow(
                                Box::new(ExprInstruction::Number("1".to_string())),
                                Box::new(ExprInstruction::Number("2.2".to_string())),
                            ))]
                            .into(),
                            ..Default::default()
                        },
                    },
                    StmtInstruction::Expr(ExprInstruction::Call {
                        name: 'f',
                        args: vec![],
                    }),
                ],
                source_locations: vec![4],
                file: "".into(),
            })
            .expect_err("expected error");
        assert_eq!(err.call_stack[0].line, 2);
        assert_eq!(err.call_stack[1].line, 4);
    }
}
