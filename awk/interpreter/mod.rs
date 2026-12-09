//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use array::Array;
use builtins::{
    builtin_gsub_on_target, builtin_match, builtin_sprintf, call_simple_builtin, print_to_string,
    run_system, sprintf,
};
use io::{ReadFiles, ReadPipes, RecordSeparator, WriteFiles, WritePipes};
use main_input::MainInput;
pub use output::{flush_stdout, stdout_write_error};
use rand::rngs::SmallRng;
use rand::{Rng, SeedableRng};
use record::{record_index, FieldSeparator, FieldsState, Record};
use stack::{
    compare_op, numeric_op, ArrayElementRef, ArrayIterator, ExecutionResult, Stack, StackMemory,
    StackValue,
};
use string::AwkString;
use value::{AwkRefType, AwkValue, AwkValueRef, AwkValueVariant};

use crate::charset;
use crate::compiler::escape_string_contents;
use crate::program::{
    Action, BuiltinFunction, Constant, Function, OpCode, Pattern, Program, SourceMap, SpecialVar,
};
use crate::regex::Regex;
use std::collections::HashMap;
use std::ffi::CString;
use std::fmt::Write;
use std::iter;
use std::os::unix::ffi::OsStringExt;
use std::rc::Rc;
use std::time::SystemTime;

mod array;
mod builtins;
mod format;
mod io;
mod main_input;
mod output;
mod record;
mod stack;
mod string;
mod value;

#[cfg(test)]
mod tests;

/// The room on the operand stack, in values: enough for a recursion some
/// 100000 calls deep (see `StackMemory`).
const STACK_SIZE: usize = 1 << 18;

pub(crate) fn bool_to_f64(p: bool) -> f64 {
    if p {
        1.0
    } else {
        0.0
    }
}

/// Converts the longest numeric prefix of `s` as C's strtod does, after
/// skipping leading white space; 0 if there is none.
pub(crate) fn strtod(s: &str) -> f64 {
    let s = s.trim_start_matches(STRTOD_SPACE);
    lexical::parse_partial_with_options::<f64, _, { lexical::format::C_STRING }>(
        s,
        &lexical::ParseFloatOptions::default(),
    )
    .map(|(val, _)| val)
    .unwrap_or(0.0)
}

pub(crate) fn is_integer(num: f64) -> bool {
    num.is_finite() && num.fract() == 0.0
}

pub(crate) fn swap_with_default<T: Default>(value: &mut T) -> T {
    let mut result = T::default();
    std::mem::swap(&mut result, value);
    result
}

/// The white space strtod skips, which may also surround a numeric string.
const STRTOD_SPACE: [char; 6] = [' ', '\t', '\n', '\x0b', '\x0c', '\r'];

/// Skips the decimal digits at the start of `bytes`; returns how many there were.
fn skip_digits(bytes: &mut &[u8]) -> usize {
    let count = bytes.iter().take_while(|b| b.is_ascii_digit()).count();
    *bytes = &bytes[count..];
    count
}

/// Whether all of `s`, apart from surrounding white space, is a decimal
/// number: an optional sign, digits with an optional fraction (or a fraction
/// alone), and an optional exponent.
fn looks_numeric(s: &str) -> bool {
    let mut bytes = s.trim_matches(STRTOD_SPACE).as_bytes();
    if let [b'+' | b'-', rest @ ..] = bytes {
        bytes = rest;
    }
    let mut digits = skip_digits(&mut bytes);
    if let [b'.', rest @ ..] = bytes {
        bytes = rest;
        digits += skip_digits(&mut bytes);
    }
    if digits == 0 {
        return false;
    }
    if let [b'e' | b'E', rest @ ..] = bytes {
        bytes = rest;
        if let [b'+' | b'-', rest @ ..] = bytes {
            bytes = rest;
        }
        if skip_digits(&mut bytes) == 0 {
            return false;
        }
    }
    bytes.is_empty()
}

pub(crate) fn maybe_numeric_string<S: Into<AwkString>>(str: S) -> AwkString {
    let mut str = str.into();
    str.is_numeric = looks_numeric(str.as_str());
    str
}

struct GlobalEnv {
    convfmt: AwkString,
    fs: FieldSeparator,
    ofs: AwkString,
    ors: AwkString,
    ofmt: AwkString,
    rs: RecordSeparator,
    nr: i64,
    fnr: i64,
    nf: usize,
    /// Cached FS combined with newline for paragraph mode (RS="").
    /// Invalidated when FS or RS changes.
    paragraph_fs_cache: Option<FieldSeparator>,
}

impl GlobalEnv {
    fn set(&mut self, var: SpecialVar, value: &mut AwkValue) -> Result<(), String> {
        let as_string = |value: &mut AwkValue| value.clone().scalar_to_string(&self.convfmt);
        match var {
            SpecialVar::Convfmt => self.convfmt = as_string(value)?,
            SpecialVar::Fs => {
                self.fs = as_string(value)?.try_into()?;
                self.paragraph_fs_cache = None;
            }
            SpecialVar::Ofmt => self.ofmt = as_string(value)?,
            SpecialVar::Ofs => self.ofs = as_string(value)?,
            SpecialVar::Ors => self.ors = as_string(value)?,
            SpecialVar::Rs => {
                self.rs = as_string(value)?.try_into()?;
                self.paragraph_fs_cache = None;
            }
            SpecialVar::Nr => self.nr = value.scalar_as_f64() as i64,
            SpecialVar::Fnr => self.fnr = value.scalar_as_f64() as i64,
            SpecialVar::Nf => self.nf = value.scalar_as_f64() as usize,
            _ => {
                // not needed
            }
        }

        Ok(())
    }
}

impl Default for GlobalEnv {
    fn default() -> Self {
        Self {
            convfmt: AwkString::from("%.6g"),
            fs: FieldSeparator::Default,
            ofs: AwkString::from(" "),
            ors: AwkString::from("\n"),
            ofmt: AwkString::from("%.6g"),
            rs: RecordSeparator::Char(b'\n'),
            nr: 0,
            fnr: 0,
            nf: 0,
            paragraph_fs_cache: None,
        }
    }
}

impl GlobalEnv {
    /// Returns the effective FS for the current record. In paragraph mode
    /// (RS=""), newline is always a field separator per POSIX, so the FS is
    /// combined with `\n`. The result is cached and only recomputed when
    /// FS or RS changes.
    fn effective_fs(&mut self) -> Result<&FieldSeparator, String> {
        if !matches!(self.rs, RecordSeparator::Null) {
            return Ok(&self.fs);
        }
        if let Some(ref cached) = self.paragraph_fs_cache {
            return Ok(cached);
        }
        let combined = match &self.fs {
            FieldSeparator::Default | FieldSeparator::Null | FieldSeparator::CharOrNewline(_) => {
                None
            }
            FieldSeparator::Char(c) => Some(FieldSeparator::CharOrNewline(*c)),
            FieldSeparator::Ere(re) => {
                let pattern = format!("\n|{}", re.pattern());
                Some(FieldSeparator::Ere(Rc::new(Regex::new(
                    charset::to_cstring(&pattern)?,
                )?)))
            }
        };
        match combined {
            Some(fs) => {
                self.paragraph_fs_cache = Some(fs);
                Ok(self.paragraph_fs_cache.as_ref().unwrap())
            }
            None => Ok(&self.fs),
        }
    }
}

struct Interpreter {
    globals: Vec<AwkValueRef>,
    constants: Vec<Constant>,
    write_files: WriteFiles,
    read_files: ReadFiles,
    write_pipes: WritePipes,
    read_pipes: ReadPipes,
    rand_seed: u64,
    rng: SmallRng,
    /// Where the files of the program start, for the lines of errors.
    source_map: SourceMap,
}

/// The report of the runtime error `error`, with the calls it happened in,
/// their lines found in `source_map`.
fn stack_trace(error: String, stack: Stack, source_map: &SourceMap) -> String {
    let mut result = format!("runtime error: {}\ncall trace:\n", error);
    let error_location = stack.source_locations[stack.ip as usize];
    let (file, line) = source_map.locate(error_location.line);
    writeln!(
        result,
        "=> {} at {}:{}:{}",
        stack.current_function_name, file, line, error_location.column
    )
    .expect("error writing to string");
    // the innermost calls and the outermost: a deep recursion has
    // thousands, which would bury the error
    const INNERMOST: usize = 9;
    let frames = stack.call_frames.len();
    for (n, frame) in stack.call_frames.iter().rev().enumerate() {
        if n == INNERMOST && frames > INNERMOST + 1 {
            writeln!(result, "=> ... {} more calls", frames - INNERMOST - 1)
                .expect("error writing to string");
        }
        if n >= INNERMOST && n + 1 < frames {
            continue;
        }
        let source_location = frame.source_locations[frame.ip as usize];
        let (file, line) = source_map.locate(source_location.line);
        writeln!(
            result,
            "=> {} at {}:{}:{}",
            frame.function_name, file, line, source_location.column
        )
        .expect("error writing to string");
    }

    result
}

impl Interpreter {
    /// Close `name` in every I/O table (a name may have been opened for both
    /// reading and writing). POSIX: close shall return 0 if the close was
    /// successful and non-zero otherwise (e.g. the name was not open). Surface
    /// any non-zero status (a failure, or the exit status of a pipe's
    /// command), else 0, else -1 when nothing matched.
    fn close_streams(&mut self, name: &str) -> i32 {
        if self.write_pipes.is_open(name) || self.read_pipes.is_open(name) {
            // the command's output comes after awk's so far; a failed write
            // shows at the end of the run
            let _ = self.before_command();
        }
        let results = [
            self.write_files.close_file(name),
            self.read_files.close_file(name),
            self.write_pipes.close_pipe(name),
            self.read_pipes.close_pipe(name),
        ];
        if results.iter().all(Option::is_none) {
            -1
        } else {
            results
                .iter()
                .flatten()
                .copied()
                .find(|&s| s != 0)
                .unwrap_or(0)
        }
    }

    /// Writes out the output awk has collected, before a command starts or
    /// is waited for: the command's output must come after it, and the
    /// command may read the files awk wrote.
    fn before_command(&mut self) -> Result<(), String> {
        output::flush_stdout()?;
        self.write_files.flush_all();
        self.write_pipes.flush_all();
        Ok(())
    }

    /// Ends the output at the end of the run: writes out standard output,
    /// closes the output files, then closes the pipes, waiting for their
    /// commands, whose output comes after awk's and which may read those
    /// files: an error if a file could not be written.  A failure to write standard output is remembered
    /// (see [`output::stdout_write_error`]) for the caller, which reports
    /// it keeping the exit status.
    fn finish_output(&mut self) -> Result<(), String> {
        let _ = output::flush_stdout();
        // the commands may read the files
        let files = self.write_files.close_all();
        self.write_pipes = WritePipes::default();
        self.read_pipes = ReadPipes::default();
        files
    }

    /// Increment a special counter global (NR or FNR) by one, keeping its
    /// `AwkValue` and the cached `global_env` copy in sync via `assign`.
    /// Borrowing a global mutably while `global_env` is also borrowed mutably
    /// breaks the stacked-borrows rules, so the cell is reached via a raw pointer.
    fn bump_counter(&mut self, var: SpecialVar, global_env: &mut GlobalEnv) -> Result<(), String> {
        let ptr = self.globals[var as usize].get();
        let next = unsafe { (*ptr).scalar_as_f64() } + 1.0;
        unsafe { &mut *ptr }.assign(next, global_env)?;
        Ok(())
    }

    /// Lazily split `record` if its numbered fields are pending, and sync `NF`.
    fn sync_record_fields(
        &self,
        record: &Record,
        global_env: &mut GlobalEnv,
    ) -> Result<(), String> {
        if let Some(last_field) = record.ensure_split()? {
            // SAFETY: `self.globals` is never borrowed mutably while executing,
            // and `SpecialVar::Nf` is always a valid global slot.
            let nf = unsafe { &mut *self.globals[SpecialVar::Nf as usize].get() };
            nf.value = AwkValueVariant::Number(last_field as f64);
            global_env.nf = last_field;
        }
        Ok(())
    }

    /// Before mutating through a previously obtained lvalue pointer, ensure
    /// `record` is split if the lvalue targets a numbered field (`$1..`) or
    /// `NF` (e.g. `$2 = ($0 = "a b c")` or `for (NF in a) { $0 = ... }`).
    #[inline]
    fn ensure_split_for_lvalue(
        &self,
        lvalue_ptr: *mut AwkValue,
        record: &Record,
        global_env: &mut GlobalEnv,
    ) -> Result<(), String> {
        if !record.is_split() {
            // SAFETY: `lvalue_ptr` is valid by stack invariance; read only the
            // `Copy` `ref_type` before `sync_record_fields` writes `fields[1..]`.
            let ref_type = unsafe { (*lvalue_ptr).ref_type };
            if matches!(
                ref_type,
                AwkRefType::Field(1..) | AwkRefType::SpecialGlobalVar(SpecialVar::Nf)
            ) {
                self.sync_record_fields(record, global_env)?;
            }
        }
        Ok(())
    }

    /// Execute a `CallBuiltin` opcode: dispatch to the I/O, getline, and other
    /// builtins that need interpreter state (`self`), the current input file, or
    /// the operand stack. Returns the resulting [`FieldsState`] so the caller can
    /// recompute `$0`/fields when a getline assignment changed them; builtins
    /// that don't touch fields return [`FieldsState::Ok`]. Builtins that need
    /// none of this state are delegated to [`call_simple_builtin`].
    fn call_builtin<'a>(
        &mut self,
        function: BuiltinFunction,
        argc: u16,
        record: &Record,
        stack: &mut Stack<'a, 'a>,
        global_env: &mut GlobalEnv,
        main_input: &mut MainInput,
    ) -> Result<FieldsState, String> {
        let mut fields_state = FieldsState::Ok;
        match function {
            BuiltinFunction::Match => {
                let (start, len) = builtin_match(stack, global_env)?;
                // Update via `assign` so RSTART/RLENGTH keep their
                // `SpecialGlobalVar` ref_type; reach the cells through raw
                // pointers because borrowing `self.globals` mutably would break
                // the stacked borrows rules.
                unsafe { &mut *self.globals[SpecialVar::Rstart as usize].get() }
                    .assign(start, global_env)?;
                unsafe { &mut *self.globals[SpecialVar::Rlength as usize].get() }
                    .assign(len, global_env)?;
            }
            BuiltinFunction::RedirectedPrintfTruncate
            | BuiltinFunction::RedirectedPrintfAppend
            | BuiltinFunction::RedirectedPrintTruncate
            | BuiltinFunction::RedirectedPrintAppend => {
                let filename = stack
                    .pop_scalar_value()?
                    .scalar_to_string(&global_env.convfmt)?;
                let is_printf = matches!(
                    function,
                    BuiltinFunction::RedirectedPrintfTruncate
                        | BuiltinFunction::RedirectedPrintfAppend
                );
                let str = if is_printf {
                    builtin_sprintf(stack, argc - 1, global_env)?
                } else {
                    print_to_string(stack, argc - 1, global_env)?
                };
                let is_append = matches!(
                    function,
                    BuiltinFunction::RedirectedPrintfAppend
                        | BuiltinFunction::RedirectedPrintAppend
                );
                self.write_files.write(&filename, &str, is_append)?;
            }
            BuiltinFunction::RedirectedPrintPipe | BuiltinFunction::RedirectedPrintfPipe => {
                let command = stack
                    .pop_scalar_value()?
                    .scalar_to_string(&global_env.convfmt)?;
                let str = if function == BuiltinFunction::RedirectedPrintPipe {
                    print_to_string(stack, argc - 1, global_env)?
                } else {
                    builtin_sprintf(stack, argc - 1, global_env)?
                };
                if !self.write_pipes.is_open(&command) {
                    self.before_command()?;
                }
                self.write_pipes.write(command, str)?;
            }
            BuiltinFunction::Close => {
                let filename = stack
                    .pop_scalar_value()?
                    .scalar_to_string(&global_env.convfmt)?;
                stack.push_value(self.close_streams(&filename) as f64)?;
            }
            BuiltinFunction::FFlush => {
                let expr_str = if argc == 1 {
                    stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?
                } else {
                    AwkString::default()
                };
                let result = if expr_str.is_empty() {
                    let stdout_ok = output::flush_stdout().is_ok();
                    let files_ok = self.write_files.flush_all();
                    stdout_ok && files_ok && self.write_pipes.flush_all()
                } else {
                    // the name is open as a file, a pipe or both
                    let file = self.write_files.flush_file(&expr_str);
                    let pipe = self.write_pipes.flush_file(&expr_str);
                    match (file, pipe) {
                        (None, None) => false,
                        (file, pipe) => file.unwrap_or(true) && pipe.unwrap_or(true),
                    }
                };
                stack.push_value(if result { 0.0 } else { -1.0 })?;
            }
            BuiltinFunction::GetLine => {
                // read before taking the target, which may be a global the
                // main input sets (FILENAME, FNR)
                let next_record = main_input.next_record(&self.globals, global_env, record)?;
                let var_ptr = stack.pop_ref_ptr();
                self.ensure_split_for_lvalue(var_ptr, record, global_env)?;
                let var = unsafe { &mut *var_ptr };
                var.ensure_value_is_scalar()?;
                if let Some(next_record) = next_record {
                    fields_state = var.assign(maybe_numeric_string(next_record), global_env)?;
                    // `getline` (from the main input) advances both NR and FNR.
                    self.bump_counter(SpecialVar::Nr, global_env)?;
                    self.bump_counter(SpecialVar::Fnr, global_env)?;
                    stack.push_value(1.0)?;
                } else {
                    stack.push_value(0.0)?;
                }
            }
            BuiltinFunction::GetLineFromFile | BuiltinFunction::GetLineFromPipe => {
                // the file or command is under the target, which is evaluated after it
                let (filename, var_ptr) = stack.pop_scalar_under_ref_ptr()?;
                self.ensure_split_for_lvalue(var_ptr, record, global_env)?;
                let var = unsafe { &mut *var_ptr };
                var.ensure_value_is_scalar()?;
                let filename = filename.scalar_to_string(&global_env.convfmt)?;
                if function == BuiltinFunction::GetLineFromPipe
                    && !self.read_pipes.is_open(&filename)
                {
                    self.before_command()?;
                }
                if function == BuiltinFunction::GetLineFromFile
                    && !self.read_files.is_open(&filename)
                {
                    // what awk wrote to the file is there to be read
                    self.write_files.flush_file(&filename);
                }
                let maybe_next_record = if function == BuiltinFunction::GetLineFromFile {
                    self.read_files.read_next_record(filename, &global_env.rs)
                } else {
                    self.read_pipes.read_next_record(filename, &global_env.rs)
                };
                match maybe_next_record {
                    Ok(Some(next_record)) => {
                        // POSIX 85922-85953: neither `cmd | getline` nor
                        // `getline < file` modifies NR or FNR.
                        fields_state = var.assign(maybe_numeric_string(next_record), global_env)?;
                        stack.push_value(1.0)?;
                    }
                    Ok(None) => {
                        stack.push_value(0.0)?;
                    }
                    Err(_) => {
                        // Per POSIX, getline returns -1 on error
                        stack.push_value(-1.0)?;
                    }
                }
            }
            BuiltinFunction::System => {
                let command: CString = stack
                    .pop_scalar_value()?
                    .scalar_to_string(&global_env.convfmt)?
                    .try_into()?;
                self.before_command()?;
                stack.push_value(run_system(&command) as f64)?;
            }
            BuiltinFunction::Rand => {
                let rand = self.rng.random_range(0.0..1.0);
                stack.push_value(rand)?;
            }
            BuiltinFunction::Srand => {
                let seed = if argc == 1 {
                    stack.pop_scalar_value()?.scalar_as_f64() as u64
                } else {
                    SystemTime::now()
                        .duration_since(SystemTime::UNIX_EPOCH)
                        .expect("time went backwards")
                        .as_secs()
                };
                stack.push_value(self.rand_seed as f64)?;
                self.rand_seed = seed;
                self.rng = SmallRng::seed_from_u64(self.rand_seed);
            }
            BuiltinFunction::Gsub | BuiltinFunction::Sub => {
                let repl = stack
                    .pop_scalar_value()?
                    .scalar_to_string(&global_env.convfmt)?;
                let ere = stack.pop_scalar_value()?.into_ere(&global_env.convfmt)?;
                let in_str_ptr = stack.pop_ref_ptr();
                self.ensure_split_for_lvalue(in_str_ptr, record, global_env)?;
                let in_str = unsafe { &mut *in_str_ptr };
                fields_state = builtin_gsub_on_target(
                    stack,
                    global_env,
                    &ere,
                    &repl,
                    in_str,
                    function == BuiltinFunction::Sub,
                )?;
            }
            other => fields_state = call_simple_builtin(other, argc, stack, global_env)?,
        }
        Ok(fields_state)
    }

    fn run(
        &mut self,
        action: &Action,
        functions: &[Function],
        record: &mut Record,
        stack: &mut StackMemory,
        global_env: &mut GlobalEnv,
        main_input: &mut MainInput,
    ) -> Result<ExecutionResult, String> {
        let mut stack = Stack::new(action, stack);
        let result = self.run_internal(functions, record, &mut stack, global_env, main_input);
        match result {
            Err(err) => Err(stack_trace(err, stack, &self.source_map)),
            Ok(result) => {
                if !matches!(result, ExecutionResult::Expression(_)) {
                    stack.unwind_iterators();
                }
                Ok(result)
            }
        }
    }

    fn run_internal<'a>(
        &mut self,
        functions: &'a [Function],
        record: &Record,
        stack: &mut Stack<'a, 'a>,
        global_env: &mut GlobalEnv,
        main_input: &mut MainInput,
    ) -> Result<ExecutionResult, String> {
        // # Safety
        // To meat the requirements of stacked borrows (as checked by miri),
        // the `globals` member of `Interpreter` cannot be
        // borrowed mutably, otherwise dereferencing the pointers
        // to global values in the stack would be unsound.
        let mut fields_state = FieldsState::Ok;
        while let Some(instruction) = stack.next_instruction() {
            let mut ip_increment: isize = 1;
            match instruction {
                OpCode::Add => {
                    numeric_op!(stack, +);
                }
                OpCode::Sub => {
                    numeric_op!(stack,  -);
                }
                OpCode::Mul => {
                    numeric_op!(stack,  *);
                }
                OpCode::Div => {
                    numeric_op!(stack,  /);
                }
                OpCode::Mod => {
                    numeric_op!(stack,  %);
                }
                OpCode::Pow => {
                    let rhs = stack.pop_scalar_value()?.scalar_as_f64();
                    let lhs = stack.pop_scalar_value()?.scalar_as_f64();
                    stack.push_value(lhs.powf(rhs))?;
                }
                OpCode::Le => {
                    compare_op!(stack, &global_env.convfmt, <=);
                }
                OpCode::Lt => {
                    compare_op!(stack, &global_env.convfmt, <);
                }
                OpCode::Ge => {
                    compare_op!(stack, &global_env.convfmt, >=);
                }
                OpCode::Gt => {
                    compare_op!(stack, &global_env.convfmt, >);
                }
                OpCode::Eq => {
                    compare_op!(stack, &global_env.convfmt, ==);
                }
                OpCode::Ne => {
                    compare_op!(stack, &global_env.convfmt, !=);
                }
                OpCode::Match => {
                    let ere = stack.pop_scalar_value()?.into_ere(&global_env.convfmt)?;
                    let string = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let result = ere.matches(&string);
                    stack.push_value(bool_to_f64(result))?;
                }
                OpCode::Concat => {
                    let rhs = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let mut lhs = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    lhs.concat(&rhs);
                    stack.push_value(lhs)?;
                }
                OpCode::In => {
                    let key = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let array = stack.pop_array()?;
                    let result = array.contains(&key);
                    stack.push_value(bool_to_f64(result))?;
                }
                OpCode::Negate => {
                    let value = stack.pop_scalar_value()?.scalar_as_f64();
                    stack.push_value(-value)?;
                }
                OpCode::Not => {
                    let value = stack.pop_scalar_value()?.scalar_as_bool();
                    stack.push_value(bool_to_f64(!value))?;
                }
                OpCode::ToBool => {
                    let value = stack.pop_scalar_value()?.scalar_as_bool();
                    stack.push_value(bool_to_f64(value))?;
                }
                OpCode::PostInc => {
                    let lvalue_ptr = stack.pop_ref_ptr();
                    self.ensure_split_for_lvalue(lvalue_ptr, record, global_env)?;
                    let lvalue = unsafe { &mut *lvalue_ptr };
                    lvalue.ensure_value_is_scalar()?;
                    let expr_result = lvalue.scalar_as_f64();
                    fields_state = lvalue.assign(expr_result + 1.0, global_env)?;
                    stack.push_value(expr_result)?;
                }
                OpCode::PostDec => {
                    let lvalue_ptr = stack.pop_ref_ptr();
                    self.ensure_split_for_lvalue(lvalue_ptr, record, global_env)?;
                    let lvalue = unsafe { &mut *lvalue_ptr };
                    lvalue.ensure_value_is_scalar()?;
                    let expr_result = lvalue.scalar_as_f64();
                    fields_state = lvalue.assign(expr_result - 1.0, global_env)?;
                    stack.push_value(expr_result)?;
                }
                OpCode::PreInc => {
                    let lvalue_ptr = stack.pop_ref_ptr();
                    self.ensure_split_for_lvalue(lvalue_ptr, record, global_env)?;
                    let lvalue = unsafe { &mut *lvalue_ptr };
                    lvalue.ensure_value_is_scalar()?;
                    let expr_result = lvalue.scalar_as_f64() + 1.0;
                    fields_state = lvalue.assign(expr_result, global_env)?;
                    stack.push_value(expr_result)?;
                }
                OpCode::PreDec => {
                    let lvalue_ptr = stack.pop_ref_ptr();
                    self.ensure_split_for_lvalue(lvalue_ptr, record, global_env)?;
                    let lvalue = unsafe { &mut *lvalue_ptr };
                    lvalue.ensure_value_is_scalar()?;
                    let expr_result = lvalue.scalar_as_f64() - 1.0;
                    fields_state = lvalue.assign(expr_result, global_env)?;
                    stack.push_value(expr_result)?;
                }
                OpCode::CreateGlobalIterator(index) => {
                    let iter_var = stack.pop_ref_ptr();
                    unsafe { &mut *iter_var }.ensure_value_is_scalar()?;
                    let array = self.globals[index as usize].get();
                    let key_iter = unsafe { &mut *array }.as_array()?.key_iter();
                    // both iter_var and array are valid until the stack value is popped.
                    // The first from stack invariance, the second because its a global,
                    // so it will outlive the stack.
                    unsafe {
                        stack.push(StackValue::Iterator(ArrayIterator {
                            iter_var,
                            array,
                            key_iter,
                        }))?
                    };
                }
                OpCode::CreateLocalIterator(index) => {
                    let iter_var = stack.pop_ref_ptr();
                    unsafe { &mut *iter_var }.ensure_value_is_scalar()?;
                    let array = stack
                        .get_mut_value_ptr(index as usize)
                        .expect("invalid local index");
                    // has to be valid, by stack invariance
                    let key_iter = unsafe { &mut *array }.as_array()?.key_iter();
                    // both iter_var and array are valid, at least until this stack value is popped.
                    unsafe {
                        stack.push(StackValue::Iterator(ArrayIterator {
                            iter_var,
                            array,
                            key_iter,
                        }))?
                    };
                }
                OpCode::AdvanceIterOrJump(offset) => {
                    // if the top of the stack is not an iterator
                    // the code is malformed
                    let mut iter = stack.pop().expect("empty stack").unwrap_array_iterator();
                    // The pointer value is valid by stack invariance
                    let array = unsafe { &mut *iter.array }.as_array()?;
                    if let Some(key) = array.key_iter_next(&mut iter.key_iter) {
                        self.ensure_split_for_lvalue(iter.iter_var, record, global_env)?;
                        unsafe {
                            // `iter_var` is valid by stack invariance; assign through
                            // `assign()` so special variables (OFS, NF, ...) keep their
                            // ref_type and update global_env / fields_state.
                            fields_state = (*iter.iter_var).assign(key.to_string(), global_env)?;
                            // we only modified the key iterator, so `iter` is still valid
                            stack.push(StackValue::Iterator(iter))?;
                        }
                    } else {
                        ip_increment = offset as isize;
                    }
                }
                OpCode::EndIterator => {
                    let iter = stack.pop().expect("empty stack").unwrap_array_iterator();
                    // The pointer value is valid by stack invariance
                    unsafe { &mut *iter.array }.as_array()?.end_iterator();
                }
                OpCode::AsNumber => {
                    let val = stack.pop_scalar_value()?;
                    stack.push_value(val.scalar_as_f64())?;
                }
                OpCode::GetGlobal(index) => {
                    if index == SpecialVar::Nf as u32 {
                        self.sync_record_fields(record, global_env)?;
                    }
                    // globals outlive the stack, so this is safe even if the global is an array
                    unsafe { stack.push(StackValue::from_var(self.globals[index as usize].get()))? }
                }
                OpCode::GetLocal(index) => {
                    let value = stack
                        .get_mut_value_ptr(index as usize)
                        .expect("invalid local index");
                    // this value is valid until the stack value at `index` is popped
                    // so this preserves the stack invariance
                    unsafe { stack.push(StackValue::from_var(value))? };
                }
                OpCode::GetField => {
                    let index = record_index(stack.pop_scalar_value()?.scalar_as_f64())?;
                    if index > 0 {
                        self.sync_record_fields(record, global_env)?;
                    }
                    stack.push_value(record.read_field(index))?;
                }
                OpCode::IndexArrayGetValue => {
                    let key = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let array = stack.pop_array()?;
                    let element = array.get_value(key.into())?.clone();
                    stack.push_value(element)?
                }
                OpCode::GlobalScalarRef(index) => {
                    if index == SpecialVar::Nf as u32 {
                        self.sync_record_fields(record, global_env)?;
                    }
                    // globals outlive the stack, so this is safe
                    unsafe { stack.push_ref(self.globals[index as usize].get())? }
                }
                OpCode::LocalScalarRef(index) => {
                    let value = stack
                        .local_scalar_ref_ptr(index as usize)
                        .expect("invalid local index");
                    // this value is valid until the stack value at `index` is popped
                    // so this preserves the stack invariance
                    unsafe { stack.push_ref(value)? };
                }
                OpCode::FieldRef => {
                    let index = record_index(stack.pop_scalar_value()?.scalar_as_f64())?;
                    if index > 0 {
                        self.sync_record_fields(record, global_env)?;
                    }
                    record.check_growth(index)?;
                    // The boxed cell keeps this pointer valid across later field
                    // growth, and fields outlive the stack, so this is safe.
                    unsafe { stack.push_ref(record.field_ref_ptr(index))? };
                }
                OpCode::IndexArrayGetRef => {
                    let key = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let array = stack.pop_array_ptr()?;
                    // safe by type invariance
                    let (value_index, key) =
                        unsafe { &mut *array }.as_array()?.element_ref(key.into());
                    // array is valid at least until this stack value is popped by stack invariance,
                    // so this is safe
                    unsafe {
                        stack.push(StackValue::ArrayElementRef(ArrayElementRef {
                            array,
                            value_index,
                            key,
                        }))?
                    };
                }
                OpCode::Assign => {
                    let value = stack.pop_scalar_value()?;
                    let lvalue_ptr = stack.pop_ref_ptr();
                    self.ensure_split_for_lvalue(lvalue_ptr, record, global_env)?;
                    let lvalue = unsafe { &mut *lvalue_ptr };
                    lvalue.ensure_value_is_scalar()?;
                    fields_state = lvalue.assign(value.clone(), global_env)?;
                    stack.push_value(value)?;
                }
                OpCode::AppendAssign => {
                    let tail = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let lvalue_ptr = stack.pop_ref_ptr();
                    self.ensure_split_for_lvalue(lvalue_ptr, record, global_env)?;
                    let lvalue = unsafe { &mut *lvalue_ptr };
                    lvalue.ensure_value_is_scalar()?;
                    match &mut lvalue.value {
                        // the compiler only appends to plain variables, so
                        // there is no special variable or field to update
                        AwkValueVariant::String(s) if lvalue.ref_type == AwkRefType::None => {
                            s.concat(&tail)
                        }
                        _ => {
                            let mut s = lvalue.clone().scalar_to_string(&global_env.convfmt)?;
                            s.concat(&tail);
                            fields_state = lvalue.assign(s, global_env)?;
                        }
                    }
                }
                OpCode::DeleteElement => {
                    let key = stack
                        .pop_scalar_value()?
                        .scalar_to_string(&global_env.convfmt)?;
                    let array = stack.pop_array()?;
                    array.delete(&key);
                }
                OpCode::ClearArray => {
                    let array = stack.pop_array()?;
                    array.clear();
                }
                OpCode::JumpIfFalse(offset) => {
                    let condition = stack.pop_scalar_value()?.scalar_as_bool();
                    if !condition {
                        ip_increment = offset as isize;
                    }
                }
                OpCode::JumpIfTrue(offset) => {
                    let condition = stack.pop_scalar_value()?.scalar_as_bool();
                    if condition {
                        ip_increment = offset as isize;
                    }
                }
                OpCode::Jump(offset) => {
                    ip_increment = offset as isize;
                }
                OpCode::Call(id) => {
                    stack.call_function(&functions[id as usize]);
                    ip_increment = 0;
                }
                OpCode::CallBuiltin { function, argc } => {
                    fields_state =
                        self.call_builtin(function, argc, record, stack, global_env, main_input)?;
                }
                OpCode::PushConstant(index) => match &self.constants[index as usize] {
                    Constant::Number(num) => stack.push_value(*num)?,
                    Constant::String(s) => stack.push_value(AwkString::from(s.clone()))?,
                    // POSIX 85654: a standalone /ere/ evaluates to the numeric
                    // result of `$0 ~ /ere/` (1 or 0).
                    Constant::Regex(ere) => {
                        stack.push_value(bool_to_f64(record.matches_ere(ere)))?
                    }
                },
                OpCode::PushEre(index) => match &self.constants[index as usize] {
                    Constant::Regex(ere) => stack.push_value(AwkValue::ere_operand(ere.clone()))?,
                    _ => unreachable!("PushEre of a constant that is not an ERE"),
                },
                OpCode::PushOne => {
                    stack.push_value(1.0)?;
                }
                OpCode::PushZero => {
                    stack.push_value(0.0)?;
                }
                OpCode::PushUninitialized => {
                    stack.push_value(AwkValue::uninitialized())?;
                }
                OpCode::PushUninitializedScalar => {
                    stack.push_value(AwkValue::uninitialized_scalar())?;
                }
                OpCode::Dup => {
                    // there has to be a value, otherwise the code is malformed
                    let mut val = stack.pop().unwrap();
                    // val is valid at least until the value preceding it is popped
                    // (by stack invariance), so this is safe
                    unsafe {
                        stack
                            .push(val.duplicate())
                            .expect("failed to push a popped value");
                        stack.push(val)?;
                    }
                }
                OpCode::Pop => {
                    stack.pop();
                }
                OpCode::Next => return Ok(ExecutionResult::Next),
                OpCode::NextFile => return Ok(ExecutionResult::NextFile),
                OpCode::Exit => {
                    let exit_code = stack.pop_scalar_value()?.scalar_as_f64();
                    return Ok(ExecutionResult::Exit(Some(exit_code as i32)));
                }
                OpCode::ExitKeepingStatus => return Ok(ExecutionResult::Exit(None)),
                OpCode::Return => {
                    let return_value = stack.pop_scalar_value()?;
                    stack.restore_caller();
                    stack.push_value(return_value)?;
                }
                OpCode::Invalid => panic!("invalid opcode"),
            }
            match fields_state {
                FieldsState::Ok => {
                    // no need to recompute anything
                }
                FieldsState::RecordChanged => {
                    record.mark_dirty(global_env)?;
                }
                FieldsState::FieldChanged { changed_field } => {
                    // there are no active field references at this point, so this is safe
                    unsafe { record.recompute_record(global_env, changed_field, false)? };
                    let nf = unsafe { &mut *self.globals[SpecialVar::Nf as usize].get() };
                    nf.assign(record.get_last_field() as f64, global_env)?;
                }
                FieldsState::NfChanged => unsafe {
                    record.recompute_record(global_env, global_env.nf, true)?;
                },
            }
            fields_state = FieldsState::Ok;
            stack.ip += ip_increment;
        }
        Ok(ExecutionResult::Expression(
            stack
                .pop()
                // there are no active references to stack values at this point, so this is safe
                .map(|sv| unsafe { sv.into_owned() })
                .unwrap_or_default(),
        ))
    }

    fn new(args: Array, env: Array, constants: Vec<Constant>, program_globals: usize) -> Self {
        let mut globals = (0..SpecialVar::Count as usize + program_globals)
            .map(|_| AwkValueRef::new(AwkValue::uninitialized()))
            .collect::<Vec<AwkValueRef>>();

        *globals[SpecialVar::Argc as usize].get_mut() = AwkValue::from(args.len() as f64)
            .into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Argc));
        *globals[SpecialVar::Argv as usize].get_mut() =
            AwkValue::from(args).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Argv));
        *globals[SpecialVar::Convfmt as usize].get_mut() = AwkValue::from("%.6g".to_string())
            .into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Convfmt));
        *globals[SpecialVar::Environ as usize].get_mut() =
            AwkValue::from(env).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Environ));
        // no input file is open yet, as in gawk, mawk and busybox awk
        *globals[SpecialVar::Filename as usize].get_mut() = AwkValue::from(String::new())
            .into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Filename));
        *globals[SpecialVar::Fnr as usize].get_mut() =
            AwkValue::from(0.0).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Fnr));
        *globals[SpecialVar::Fs as usize].get_mut() =
            AwkValue::from(" ").into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Fs));
        *globals[SpecialVar::Nf as usize].get_mut() =
            AwkValue::from(0.0).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Nf));
        *globals[SpecialVar::Nr as usize].get_mut() =
            AwkValue::from(0.0).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Nr));
        *globals[SpecialVar::Ofmt as usize].get_mut() = AwkValue::from("%.6g".to_string())
            .into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Ofmt));
        *globals[SpecialVar::Ofs as usize].get_mut() =
            AwkValue::from(" ".to_string()).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Ofs));
        *globals[SpecialVar::Ors as usize].get_mut() = AwkValue::from("\n".to_string())
            .into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Ors));
        *globals[SpecialVar::Rlength as usize].get_mut() =
            AwkValue::from(0.0).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Rlength));
        *globals[SpecialVar::Rs as usize].get_mut() =
            AwkValue::from("\n".to_string()).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Rs));
        *globals[SpecialVar::Rstart as usize].get_mut() =
            AwkValue::from(0.0).into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Rstart));
        *globals[SpecialVar::Subsep as usize].get_mut() = AwkValue::from("\x1c".to_string())
            .into_ref(AwkRefType::SpecialGlobalVar(SpecialVar::Subsep));

        Self {
            globals,
            constants,
            write_files: WriteFiles::default(),
            read_files: ReadFiles::default(),
            write_pipes: WritePipes::default(),
            read_pipes: ReadPipes::default(),
            rand_seed: 0,
            rng: SmallRng::seed_from_u64(0),
            source_map: SourceMap::default(),
        }
    }
}

fn is_valid_variable(s: &str) -> bool {
    s.chars()
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
}

fn parse_assignment(s: &str) -> Option<(&str, &str)> {
    let (lhs, rhs) = s.split_once('=')?;
    if is_valid_variable(lhs) {
        Some((lhs, rhs))
    } else {
        None
    }
}

/// A command-line `-F` or `-v` option, kept in command-line order.
pub enum CliAssignment {
    FieldSeparator(String),
    Assignment(String),
}

fn set_globals_with_assignment_arguments(
    interpreter: &mut Interpreter,
    globals: &HashMap<String, u32>,
    function_names: &std::collections::HashSet<String>,
    global_env: &mut GlobalEnv,
    assignments: &[CliAssignment],
) -> Result<(), String> {
    for assignment in assignments {
        match assignment {
            CliAssignment::FieldSeparator(separator) => {
                // POSIX: `-F sepstring` is equivalent to `-v FS=sepstring`, so the
                // separator undergoes the same escape processing (e.g. `-F '\t'` is a
                // tab), matching the -v path below.
                let separator = escape_string_contents(separator)?;
                interpreter.globals[SpecialVar::Fs as usize]
                    .get_mut()
                    .assign(AwkString::from(separator), global_env)?;
            }
            CliAssignment::Assignment(s) => {
                let Some((var, value)) = parse_assignment(s) else {
                    return Err(gettextrs::gettext!("invalid -v assignment '{}'", s));
                };
                if function_names.contains(var) {
                    return Err(format!("'{}' is a function, not a variable", var));
                }
                let value = escape_string_contents(value)?;
                if let Some(&global_index) = globals.get(var) {
                    let target = interpreter.globals[global_index as usize].get_mut();
                    target.ensure_value_is_scalar()?;
                    target.assign(maybe_numeric_string(value), global_env)?;
                }
            }
        }
    }
    Ok(())
}

pub fn interpret(
    program: Program,
    args: &[String],
    cli_assignments: &[CliAssignment],
) -> Result<i32, String> {
    let args = iter::once(("0".to_string(), AwkValue::from("awk")))
        .chain(args.iter().enumerate().map(|(index, s)| {
            (
                (index + 1).to_string(),
                maybe_numeric_string(s.as_str()).into(),
            )
        }))
        .collect();

    let env = std::env::vars_os()
        .map(|(k, v)| {
            let k = charset::decode(k.into_vec());
            (k, maybe_numeric_string(charset::decode(v.into_vec())))
        })
        .collect();

    let mut stack = StackMemory::new(STACK_SIZE);
    let mut current_record = Record::default();
    let mut interpreter = Interpreter::new(args, env, program.constants, program.globals_count);
    interpreter.source_map = program.source_map;
    let mut global_env = GlobalEnv::default();
    let mut range_pattern_started = vec![false; program.rules.len()];
    let mut exit_status = 0;

    let function_names: std::collections::HashSet<String> = program
        .functions
        .iter()
        .map(|f| f.name.to_string())
        .collect();

    set_globals_with_assignment_arguments(
        &mut interpreter,
        &program.globals,
        &function_names,
        &mut global_env,
        cli_assignments,
    )?;

    let mut main_input = MainInput::new(program.globals, function_names);
    // the run proper; whatever ends it, the output awk has collected is
    // written out
    let result = (|| -> Result<i32, String> {
        for action in program.begin_actions {
            let begin_result = interpreter.run(
                &action,
                &program.functions,
                &mut current_record,
                &mut stack,
                &mut global_env,
                &mut main_input,
            )?;
            match begin_result {
                ExecutionResult::Exit(status) => {
                    // `exit` in BEGIN skips the input, but not the END actions
                    exit_status = status.unwrap_or(exit_status);
                    main_input.finish();
                    break;
                }
                ExecutionResult::Next => {
                    return Err("next statement cannot be used in BEGIN".to_string());
                }
                ExecutionResult::NextFile => {
                    return Err("nextfile statement cannot be used in BEGIN".to_string());
                }
                ExecutionResult::Expression(_) => {}
            }
        }

        if program.rules.is_empty() && program.end_actions.is_empty() {
            return Ok(exit_status);
        }

        'record_loop: while let Some(record) =
            main_input.next_record(&interpreter.globals, &mut global_env, &current_record)?
        {
            let fs = global_env.effective_fs()?;
            current_record.reset(record, fs);

            global_env.fnr = global_env.fnr.saturating_add(1);
            global_env.nr = global_env.nr.saturating_add(1);
            interpreter.globals[SpecialVar::Fnr as usize]
                .get_mut()
                .value = AwkValue::from(global_env.fnr as f64).value;
            interpreter.globals[SpecialVar::Nr as usize].get_mut().value =
                AwkValue::from(global_env.nr as f64).value;

            for (i, rule) in program.rules.iter().enumerate() {
                // a `next`, `nextfile` or `exit` in a function a pattern calls
                let mut control = None;
                let should_execute = match &rule.pattern {
                    Pattern::All => true,
                    Pattern::Expr(expr) => interpreter
                        .run(
                            expr,
                            &program.functions,
                            &mut current_record,
                            &mut stack,
                            &mut global_env,
                            &mut main_input,
                        )?
                        .pattern_matched(&mut control),
                    Pattern::Range { start, end } => {
                        if range_pattern_started[i] {
                            let end_matches = interpreter
                                .run(
                                    end,
                                    &program.functions,
                                    &mut current_record,
                                    &mut stack,
                                    &mut global_env,
                                    &mut main_input,
                                )?
                                .pattern_matched(&mut control);
                            if end_matches {
                                range_pattern_started[i] = false;
                            }
                            // range is inclusive
                            true
                        } else {
                            let should_start = interpreter
                                .run(
                                    start,
                                    &program.functions,
                                    &mut current_record,
                                    &mut stack,
                                    &mut global_env,
                                    &mut main_input,
                                )?
                                .pattern_matched(&mut control);
                            if should_start {
                                // Check if end also matches on the same line
                                let end_matches = interpreter
                                    .run(
                                        end,
                                        &program.functions,
                                        &mut current_record,
                                        &mut stack,
                                        &mut global_env,
                                        &mut main_input,
                                    )?
                                    .pattern_matched(&mut control);
                                // If end matches on the same line, don't keep range open
                                range_pattern_started[i] = !end_matches;
                            }
                            should_start
                        }
                    }
                };
                let rule_result = if let Some(control) = control {
                    control
                } else if should_execute {
                    interpreter.run(
                        &rule.action,
                        &program.functions,
                        &mut current_record,
                        &mut stack,
                        &mut global_env,
                        &mut main_input,
                    )?
                } else {
                    continue;
                };
                match rule_result {
                    ExecutionResult::Next => break,
                    ExecutionResult::NextFile => {
                        main_input.skip_file();
                        break;
                    }
                    ExecutionResult::Exit(status) => {
                        exit_status = status.unwrap_or(exit_status);
                        main_input.finish();
                        break 'record_loop;
                    }
                    ExecutionResult::Expression(_) => {}
                }
            }
        }

        for action in program.end_actions {
            let end_result = interpreter.run(
                &action,
                &program.functions,
                &mut current_record,
                &mut stack,
                &mut global_env,
                &mut main_input,
            )?;
            match end_result {
                ExecutionResult::Exit(status) => {
                    exit_status = status.unwrap_or(exit_status);
                    break;
                }
                ExecutionResult::Next => {
                    return Err("next statement cannot be used in END".to_string());
                }
                ExecutionResult::NextFile => {
                    return Err("nextfile statement cannot be used in END".to_string());
                }
                ExecutionResult::Expression(_) => {}
            }
        }

        Ok(exit_status)
    })();
    match result {
        Ok(status) => interpreter.finish_output().map(|()| status),
        Err(error) => {
            // what was written before the error comes before its report;
            // a failure to write it would hide the error, so it is ignored
            output::flush_stdout_quietly();
            Err(error)
        }
    }
}
