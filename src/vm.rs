use std::collections::HashMap;

use crate::chunk::{Bytecode, Chunk, Op};
use crate::interpreter::{RuntimeError, MAX_FRAMES};
use crate::value::Value;

struct Frame {
    function: Option<usize>,
    ip: usize,
    /// Stack index of local slot 0.
    base: usize,
}

pub fn run(bytecode: Bytecode) -> Result<(), RuntimeError> {
    let mut vm = Vm {
        bytecode,
        stack: Vec::new(),
        globals: HashMap::new(),
        frames: vec![Frame {
            function: None,
            ip: 0,
            base: 0,
        }],
    };

    vm.run()
}

struct Vm {
    bytecode: Bytecode,
    stack: Vec<Value>,
    globals: HashMap<String, Value>,
    frames: Vec<Frame>,
}

impl Vm {
    fn run(&mut self) -> Result<(), RuntimeError> {
        loop {
            let function = self.frame().function;
            let ip = self.frame().ip;

            let (op, line) = {
                let chunk = self.chunk(function);

                if ip >= chunk.code.len() {
                    return Ok(());
                }

                (chunk.code[ip], chunk.lines[ip])
            };

            self.frame_mut().ip += 1;

            match op {
                Op::Constant(index) => {
                    let value = self.chunk(function).constants[index].clone();
                    self.stack.push(value);
                }

                Op::Nil => self.stack.push(Value::Nil),
                Op::True => self.stack.push(Value::Bool(true)),
                Op::False => self.stack.push(Value::Bool(false)),

                Op::Pop => {
                    self.pop();
                }

                Op::DefineGlobal(index) => {
                    let name = self.name(function, index);
                    let value = self.pop();
                    self.globals.insert(name, value);
                }

                Op::GetGlobal(index) => {
                    let name = self.name(function, index);

                    match self.globals.get(&name) {
                        Some(value) => self.stack.push(value.clone()),
                        None => return Err(undefined(line, &name)),
                    }
                }

                Op::SetGlobal(index) => {
                    let name = self.name(function, index);

                    if !self.globals.contains_key(&name) {
                        return Err(undefined(line, &name));
                    }

                    let value = self.peek().clone();
                    self.globals.insert(name, value);
                }

                Op::GetLocal(slot) => {
                    let index = self.frame().base + slot;
                    let value = self.stack[index].clone();
                    self.stack.push(value);
                }

                Op::SetLocal(slot) => {
                    let index = self.frame().base + slot;
                    let value = self.peek().clone();
                    self.stack[index] = value;
                }

                Op::Equal => {
                    self.binary_value(|a, b| Value::Bool(a == b));
                }

                Op::NotEqual => {
                    self.binary_value(|a, b| Value::Bool(a != b));
                }

                Op::Greater => self.compare(line, |a, b| a > b)?,
                Op::GreaterEqual => self.compare(line, |a, b| a >= b)?,
                Op::Less => self.compare(line, |a, b| a < b)?,
                Op::LessEqual => self.compare(line, |a, b| a <= b)?,

                Op::Add => {
                    let (a, b) = self.pop_two();

                    match (a, b) {
                        (Value::Number(a), Value::Number(b)) => {
                            self.stack.push(Value::Number(a + b));
                        }
                        (Value::Str(a), Value::Str(b)) => {
                            self.stack.push(Value::Str(a + &b));
                        }
                        _ => {
                            return Err(error(
                                line,
                                "Operands must be two numbers or two strings.",
                            ));
                        }
                    }
                }

                Op::Subtract => self.arith(line, |a, b| a - b)?,
                Op::Multiply => self.arith(line, |a, b| a * b)?,

                Op::Divide => {
                    let (a, b) = self.numbers(line)?;

                    if b == 0.0 {
                        return Err(error(line, "Division by zero."));
                    }

                    self.stack.push(Value::Number(a / b));
                }

                Op::Not => {
                    let value = self.pop();
                    self.stack.push(Value::Bool(!value.is_truthy()));
                }

                Op::Negate => {
                    match self.pop() {
                        Value::Number(number) => {
                            self.stack.push(Value::Number(-number));
                        }
                        _ => return Err(error(line, "Operand must be a number.")),
                    }
                }

                Op::Print => {
                    println!("{}", self.pop());
                }

                Op::Jump(target) => {
                    self.frame_mut().ip = target;
                }

                Op::JumpIfFalse(target) => {
                    if !self.peek().is_truthy() {
                        self.frame_mut().ip = target;
                    }
                }

                Op::Call(argc) => {
                    self.call(argc, line)?;
                }

                Op::Return => {
                    let result = self.pop();

                    // The script's return ends the program.
                    if self.frames.len() == 1 {
                        return Ok(());
                    }

                    let frame = self.frames.pop().unwrap();

                    // Remove the callee and its local slots, then put the result
                    // where the call expression expects it.
                    self.stack.truncate(frame.base - 1);
                    self.stack.push(result);
                }
            }
        }
    }

    /// The callee is immediately below its arguments. Arguments already occupy
    /// the first local slots of the new frame.
    fn call(&mut self, argc: usize, line: usize) -> Result<(), RuntimeError> {
        let callee_index = self.stack.len() - argc - 1;

        let (index, name) = match &self.stack[callee_index] {
            Value::Function { index, name } => (*index, name.clone()),
            _ => return Err(error(line, "This value is not a function.")),
        };

        let expected = self.bytecode.functions[index].arity;

        if argc != expected {
            return Err(error(
                line,
                &format!("Expected {} arguments but got {}.", expected, argc),
            ));
        }

        // The script frame is not counted as a function call.
        if self.frames.len() - 1 >= MAX_FRAMES {
            return Err(error(line, "Stack overflow."));
        }

        let _ = name;

        self.frames.push(Frame {
            function: Some(index),
            ip: 0,
            base: callee_index + 1,
        });

        Ok(())
    }

    // --- Primitives --------------------------------------------------------------------

    fn chunk(&self, function: Option<usize>) -> &Chunk {
        match function {
            None => &self.bytecode.script,
            Some(i) => &self.bytecode.functions[i],
        }
    }

    fn name(&self, function: Option<usize>, index: usize) -> String {
        self.chunk(function).constants[index].to_string()
    }

    fn frame(&self) -> &Frame {
        self.frames.last().expect("a frame is always running")
    }

    fn frame_mut(&mut self) -> &mut Frame {
        self.frames.last_mut().expect("a frame is always running")
    }

    fn pop(&mut self) -> Value {
        self.stack.pop().expect("the compiler balances the stack")
    }

    fn peek(&self) -> &Value {
        self.stack.last().expect("the compiler balances the stack")
    }

    fn pop_two(&mut self) -> (Value, Value) {
        let b = self.pop();
        let a = self.pop();
        (a, b)
    }

    fn binary_value(&mut self, f: fn(Value, Value) -> Value) {
        let (a, b) = self.pop_two();
        self.stack.push(f(a, b));
    }

    fn numbers(&mut self, line: usize) -> Result<(f64, f64), RuntimeError> {
        match self.pop_two() {
            (Value::Number(a), Value::Number(b)) => Ok((a, b)),
            _ => Err(error(line, "Operands must be numbers.")),
        }
    }

    fn arith(
        &mut self,
        line: usize,
        f: fn(f64, f64) -> f64,
    ) -> Result<(), RuntimeError> {
        let (a, b) = self.numbers(line)?;
        self.stack.push(Value::Number(f(a, b)));
        Ok(())
    }

    fn compare(
        &mut self,
        line: usize,
        f: fn(f64, f64) -> bool,
    ) -> Result<(), RuntimeError> {
        let (a, b) = self.numbers(line)?;
        self.stack.push(Value::Bool(f(a, b)));
        Ok(())
    }
}

fn undefined(line: usize, name: &str) -> RuntimeError {
    error(line, &format!("Variable '{}' is not defined.", name))
}

fn error(line: usize, message: &str) -> RuntimeError {
    RuntimeError {
        line,
        message: message.to_string(),
    }
}
