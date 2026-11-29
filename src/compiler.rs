
use crate::ast::{Expr, Program, Resolved, Stmt};
use crate::chunk::{Bytecode, Chunk, Op};
use crate::token::TokenType;
use crate::value::Value;

/// AST to bytecode in one pass. Local slots come from resolver.rs.
pub fn compile(program: &Program) -> Bytecode {
    let functions = program
        .functions
        .iter()
        .map(|f| {
            let mut c = Compiler::new(Chunk::new(f.name.clone(), f.params.len()), program);
            c.in_function = true;
            c.active_locals = f.params.len();
            c.statements(&f.body);
            c.finish(f.line)
        })
        .collect();

    let mut script = Compiler::new(Chunk::new("script".to_string(), 0), program);
    script.statements(&program.stmts);
    let line = script.chunk.last_line();

    Bytecode {
        script: script.finish(line),
        functions,
    }
}

#[derive(Clone, Copy)]
struct LoopContext {
    start: usize,
    active_locals: usize,
}

struct Compiler<'a> {
    chunk: Chunk,
    program: &'a Program,
    in_function: bool,
    active_locals: usize,
    loops: Vec<LoopContext>,
}

impl<'a> Compiler<'a> {
    fn new(chunk: Chunk, program: &'a Program) -> Self {
        Compiler {
            chunk,
            program,
            in_function: false,
            active_locals: 0,
            loops: Vec::new(),
        }
    }

    fn finish(mut self, line: usize) -> Chunk {
        self.chunk.write(Op::Nil, line);
        self.chunk.write(Op::Return, line);
        self.chunk
    }

    fn statements(&mut self, stmts: &[Stmt]) {
        for stmt in stmts {
            self.statement(stmt);
        }
    }

    // --- Statements -------------------------------------------------------------------

    fn statement(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Expression(expr) => {
                let line = self.expression(expr);
                self.chunk.write(Op::Pop, line);
            }

            Stmt::Print(expr) => {
                let line = self.expression(expr);
                self.chunk.write(Op::Print, line);
            }

            Stmt::Var {
                name,
                initialiser,
                slot,
            } => {
                let line = if let Some(expr) = initialiser {
                    self.expression(expr)
                } else {
                    self.chunk.write(Op::Nil, name.line);
                    name.line
                };

                self.declare(&name.lexeme, *slot, line);

                if slot.is_some() {
                    self.active_locals += 1;
                }
            }

            Stmt::Block { body, locals } => {
                self.statements(body);
                self.end_scope(*locals);
                self.active_locals =
                    self.active_locals.saturating_sub(*locals);
            }

            Stmt::If {
                condition,
                then_branch,
                else_branch,
            } => {
                let condition_line = self.expression(condition);

                // If false, jump to the else branch (or the end).
                let false_jump = self
                    .chunk
                    .write(Op::JumpIfFalse(usize::MAX), condition_line);

                // The condition is no longer needed when it is true.
                self.chunk.write(Op::Pop, condition_line);
                self.statement(then_branch);

                // Skip the else branch after executing the then branch.
                let end_jump = self
                    .chunk
                    .write(Op::Jump(usize::MAX), condition_line);

                self.patch(false_jump);

                // The false condition remains on the stack until here.
                self.chunk.write(Op::Pop, condition_line);

                if let Some(branch) = else_branch {
                    self.statement(branch);
                }

                self.patch(end_jump);
            }

            Stmt::While { condition, body } => {
                let loop_start = self.chunk.code.len();
                let condition_line = self.expression(condition);

                let exit_jump = self
                    .chunk
                    .write(Op::JumpIfFalse(usize::MAX), condition_line);

                // Remove the truthy condition before executing the body.
                self.chunk.write(Op::Pop, condition_line);

                // Remember the locals that existed before this iteration.
                self.loops.push(LoopContext {
                    start: loop_start,
                    active_locals: self.active_locals,
                });

                self.statement(body);

                self.loops.pop();

                // Return to the condition.
                self.chunk.write(Op::Jump(loop_start), condition_line);

                self.patch(exit_jump);

                // Remove the false condition when the loop finishes.
                self.chunk.write(Op::Pop, condition_line);
            }

            Stmt::Continue { line } => {
                let loop_context = *self
                    .loops
                    .last()
                    .expect("continue outside loop should be rejected by parser");

                // Remove locals created after entering this loop iteration.
                let locals_to_remove = self
                    .active_locals
                    .saturating_sub(loop_context.active_locals);

                for _ in 0..locals_to_remove {
                    self.chunk.write(Op::Pop, *line);
                }

                // Jump back to the loop condition.
                self.chunk.write(Op::Jump(loop_context.start), *line);
            }

            Stmt::Function { index, name, slot } => {
                let function = &self.program.functions[*index];
                let value = Value::Function {
                    index: *index,
                    name: name.clone(),
                };
                let constant = self.chunk.constant(value);

                self.chunk
                    .write(Op::Constant(constant), function.line);

                self.declare(name, *slot, function.line);

                if slot.is_some() {
                    self.active_locals += 1;
                }
            }

            Stmt::Return(value) => {
                let line = if let Some(expr) = value {
                    self.expression(expr)
                } else {
                    self.chunk.write(Op::Nil, self.chunk.last_line());
                    self.chunk.last_line()
                };

                self.chunk.write(Op::Return, line);
            }
        }
    }

    // --- Expressions ------------------------------------------------------------------

    /// Emit an expression and return its source line.
    fn expression(&mut self, expr: &Expr) -> usize {
        match expr {
            Expr::Literal { value, line } => {
                match value {
                    Value::Nil => {
                        self.chunk.write(Op::Nil, *line);
                    }
                    Value::Bool(true) => {
                        self.chunk.write(Op::True, *line);
                    }
                    Value::Bool(false) => {
                        self.chunk.write(Op::False, *line);
                    }
                    _ => {
                        let constant = self.chunk.constant(value.clone());
                        self.chunk.write(Op::Constant(constant), *line);
                    }
                }

                *line
            }

            Expr::Grouping(inner) => self.expression(inner),

            Expr::Variable { name, at } => {
                match at {
                    Resolved::Local { slot, .. } => {
                        self.chunk.write(Op::GetLocal(*slot), name.line);
                    }
                    Resolved::Global => {
                        let constant = self.name_constant(&name.lexeme);
                        self.chunk.write(Op::GetGlobal(constant), name.line);
                    }
                }

                name.line
            }

            Expr::Assign { name, value, at } => {
                let line = self.expression(value);

                match at {
                    Resolved::Local { slot, .. } => {
                        self.chunk.write(Op::SetLocal(*slot), name.line);
                    }
                    Resolved::Global => {
                        let constant = self.name_constant(&name.lexeme);
                        self.chunk.write(Op::SetGlobal(constant), name.line);
                    }
                }

                line
            }

            Expr::Call {
                callee,
                paren,
                args,
            } => {
                self.expression(callee);

                for arg in args {
                    self.expression(arg);
                }

                self.chunk.write(Op::Call(args.len()), paren.line);
                paren.line
            }

            Expr::Unary { op, right } => {
                self.expression(right);

                match op.kind {
                    TokenType::Bang => {
                        self.chunk.write(Op::Not, op.line);
                    }
                    TokenType::Minus => {
                        self.chunk.write(Op::Negate, op.line);
                    }
                    _ => {}
                }

                op.line
            }

            Expr::Binary { left, op, right } => {
                self.expression(left);
                self.expression(right);

                let instruction = match op.kind {
                    TokenType::Plus => Some(Op::Add),
                    TokenType::Minus => Some(Op::Subtract),
                    TokenType::Star => Some(Op::Multiply),
                    TokenType::Slash => Some(Op::Divide),
                    TokenType::EqualEqual => Some(Op::Equal),
                    TokenType::BangEqual => Some(Op::NotEqual),
                    TokenType::Greater => Some(Op::Greater),
                    TokenType::GreaterEqual => Some(Op::GreaterEqual),
                    TokenType::Less => Some(Op::Less),
                    TokenType::LessEqual => Some(Op::LessEqual),
                    _ => None,
                };

                if let Some(instruction) = instruction {
                    self.chunk.write(instruction, op.line);
                }

                op.line
            }

            Expr::Logical { left, op, right } => {
                self.expression(left);

                match op.kind {
                    TokenType::And => {
                        // A false left operand is already the result.
                        let end_jump = self
                            .chunk
                            .write(Op::JumpIfFalse(usize::MAX), op.line);

                        self.chunk.write(Op::Pop, op.line);
                        self.expression(right);

                        self.patch(end_jump);
                    }

                    TokenType::Or => {
                        // If the left operand is truthy, it is already the result.
                        let evaluate_right = self
                            .chunk
                            .write(Op::JumpIfFalse(usize::MAX), op.line);

                        let end_jump = self
                            .chunk
                            .write(Op::Jump(usize::MAX), op.line);

                        self.patch(evaluate_right);

                        self.chunk.write(Op::Pop, op.line);
                        self.expression(right);

                        self.patch(end_jump);
                    }

                    _ => {}
                }

                op.line
            }
        }
    }

    // --- Names -------------------------------------------------------------------------

    /// Globals are stored by name. Locals are already on the stack.
    fn declare(&mut self, name: &str, slot: Option<usize>, line: usize) {
        if slot.is_none() {
            let constant = self.name_constant(name);
            self.chunk.write(Op::DefineGlobal(constant), line);
        }
    }

    fn name_constant(&mut self, name: &str) -> usize {
        self.chunk.constant(Value::Str(name.to_string()))
    }

    /// Remove locals that leave scope.
    fn end_scope(&mut self, locals: usize) {
        for _ in 0..locals {
            self.chunk.write(Op::Pop, self.chunk.last_line());
        }
    }

    /// Patch a forward jump to the current instruction.
    fn patch(&mut self, at: usize) {
        let target = self.chunk.code.len();

        match &mut self.chunk.code[at] {
            Op::Jump(destination) | Op::JumpIfFalse(destination) => {
                *destination = target;
            }
            _ => unreachable!("patch called on a non-jump instruction"),
        }
    }
}
