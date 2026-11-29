use crate::ast::{Expr, Program, Resolved, Stmt};
use crate::environment::Environment;
use crate::token::{Token, TokenType};
use crate::value::Value;

pub struct RuntimeError {
    pub line: usize,
    pub message: String,
}

enum Flow {
    Error(RuntimeError),
    Return(Value),
    Continue(usize),
}

type Exec<T> = Result<T, Flow>;

pub const MAX_FRAMES: usize = 500;

pub fn interpret(program: &Program) -> Result<(), RuntimeError> {
    let mut env = Environment::new();

    for stmt in &program.stmts {
        match execute(stmt, &mut env, program) {
            Ok(()) => {}
            Err(Flow::Return(_)) => return Ok(()),
            Err(Flow::Error(e)) => return Err(e),
            Err(Flow::Continue(line)) => {
                return Err(RuntimeError {
                    line,
                    message: "Cannot use 'continue' outside a loop.".to_string(),
                });
            }
        }
    }

    Ok(())
}

fn execute(stmt: &Stmt, env: &mut Environment, program: &Program) -> Exec<()> {
    match stmt {
        Stmt::Expression(expr) => {
            evaluate(expr, env, program)?;
        }

        Stmt::Print(expr) => {
            let value = evaluate(expr, env, program)?;
            println!("{}", value);
        }

        Stmt::Var {
            name,
            initialiser,
            ..
        } => {
            let value = match initialiser {
                Some(expr) => evaluate(expr, env, program)?,
                None => Value::Nil,
            };

            env.declare(&name.lexeme, value);
        }

        Stmt::Block { body, .. } => {
            env.push_scope();

            let result = (|| {
                for statement in body {
                    execute(statement, env, program)?;
                }
                Ok(())
            })();

            env.pop_scope();
            result?;
        }

        Stmt::If {
            condition,
            then_branch,
            else_branch,
        } => {
            if evaluate(condition, env, program)?.is_truthy() {
                execute(then_branch, env, program)?;
            } else if let Some(branch) = else_branch {
                execute(branch, env, program)?;
            }
        }

        Stmt::While { condition, body } => {
            while evaluate(condition, env, program)?.is_truthy() {
                match execute(body, env, program) {
                    Ok(()) => {}
                    Err(Flow::Continue(_)) => continue,
                    Err(flow) => return Err(flow),
                }
            }
        }

        Stmt::Continue { line } => {
            return Err(Flow::Continue(*line));
        }

        Stmt::Function { index, name, .. } => {
            env.declare(
                name,
                Value::Function {
                    index: *index,
                    name: name.clone(),
                },
            );
        }

        Stmt::Return(value) => {
            let result = match value {
                Some(expr) => evaluate(expr, env, program)?,
                None => Value::Nil,
            };

            return Err(Flow::Return(result));
        }
    }

    Ok(())
}

fn evaluate(expr: &Expr, env: &mut Environment, program: &Program) -> Exec<Value> {
    match expr {
        Expr::Literal { value, .. } => Ok(value.clone()),

        Expr::Grouping(inner) => evaluate(inner, env, program),

        Expr::Variable { name, at } => {
            let value = match at {
                Resolved::Global => env.get_global(&name.lexeme),
                Resolved::Local { depth, .. } => {
                    env.get_at(*depth, &name.lexeme)
                }
            };

            value.cloned().ok_or_else(|| undefined(name))
        }

        Expr::Assign { name, value, at } => {
            let result = evaluate(value, env, program)?;

            let assigned = match at {
                Resolved::Global => {
                    env.assign_global(&name.lexeme, result.clone())
                }
                Resolved::Local { depth, .. } => {
                    env.assign_at(*depth, &name.lexeme, result.clone())
                }
            };

            if !assigned {
                return Err(undefined(name));
            }

            Ok(result)
        }

        Expr::Call {
            callee,
            paren,
            args,
        } => {
            let callee_value = evaluate(callee, env, program)?;

            let mut values = Vec::with_capacity(args.len());
            for arg in args {
                values.push(evaluate(arg, env, program)?);
            }

            match callee_value {
                Value::Function { index, .. } => {
                    call(index, values, paren.line, env, program)
                }
                _ => Err(err(paren.line, "This value is not a function.")),
            }
        }

        Expr::Unary { op, right } => {
            let value = evaluate(right, env, program)?;

            match op.kind {
                TokenType::Bang => {
                    Ok(Value::Bool(!value.is_truthy()))
                }
                TokenType::Minus => match value {
                    Value::Number(number) => {
                        Ok(Value::Number(-number))
                    }
                    _ => Err(err(op.line, "Operand must be a number.")),
                },
                _ => unreachable!("Unknown unary operator"),
            }
        }

        Expr::Binary { left, op, right } => {
            let left_value = evaluate(left, env, program)?;
            let right_value = evaluate(right, env, program)?;

            match op.kind {
                TokenType::Plus => match (left_value, right_value) {
                    (Value::Number(a), Value::Number(b)) => {
                        Ok(Value::Number(a + b))
                    }
                    (Value::Str(a), Value::Str(b)) => {
                        Ok(Value::Str(a + &b))
                    }
                    _ => Err(err(
                        op.line,
                        "Operands must be two numbers or two strings.",
                    )),
                },

                TokenType::Minus => {
                    arith(left_value, right_value, op.line, |a, b| a - b)
                }
                TokenType::Star => {
                    arith(left_value, right_value, op.line, |a, b| a * b)
                }
                TokenType::Slash => {
                    let (a, b) = numbers(left_value, right_value, op.line)?;

                    if b == 0.0 {
                        return Err(err(op.line, "Division by zero."));
                    }

                    Ok(Value::Number(a / b))
                }

                TokenType::Greater => {
                    compare(left_value, right_value, op.line, |a, b| a > b)
                }
                TokenType::GreaterEqual => {
                    compare(left_value, right_value, op.line, |a, b| a >= b)
                }
                TokenType::Less => {
                    compare(left_value, right_value, op.line, |a, b| a < b)
                }
                TokenType::LessEqual => {
                    compare(left_value, right_value, op.line, |a, b| a <= b)
                }

                TokenType::EqualEqual => {
                    Ok(Value::Bool(left_value == right_value))
                }
                TokenType::BangEqual => {
                    Ok(Value::Bool(left_value != right_value))
                }

                _ => unreachable!("Unknown binary operator"),
            }
        }

        Expr::Logical { left, op, right } => {
            let left_value = evaluate(left, env, program)?;

            if op.kind == TokenType::Or {
                if left_value.is_truthy() {
                    return Ok(left_value);
                }
            } else if !left_value.is_truthy() {
                return Ok(left_value);
            }

            evaluate(right, env, program)
        }
    }
}

fn call(
    index: usize,
    args: Vec<Value>,
    line: usize,
    env: &mut Environment,
    program: &Program,
) -> Exec<Value> {
    let function = &program.functions[index];

    if args.len() != function.params.len() {
        return Err(err(
            line,
            &format!(
                "Expected {} arguments but got {}.",
                function.params.len(),
                args.len()
            ),
        ));
    }

    if env.frame_depth() >= MAX_FRAMES {
        return Err(err(line, "Stack overflow."));
    }

    env.push_frame();

    for (param, argument) in function.params.iter().zip(args) {
        env.declare(param, argument);
    }

    let result = (|| {
        for statement in &function.body {
            match execute(statement, env, program) {
                Ok(()) => {}
                Err(Flow::Return(value)) => return Ok(value),
                Err(Flow::Error(error)) => return Err(Flow::Error(error)),
                Err(Flow::Continue(line)) => {
                    return Err(Flow::Error(RuntimeError {
                        line,
                        message: "Cannot use 'continue' outside a loop.".to_string(),
                    }));
                }
            }
        }

        Ok(Value::Nil)
    })();

    env.pop_frame();
    result
}

fn numbers(l: Value, r: Value, line: usize) -> Exec<(f64, f64)> {
    match (l, r) {
        (Value::Number(a), Value::Number(b)) => Ok((a, b)),
        _ => Err(err(line, "Operands must be numbers.")),
    }
}

fn arith(
    l: Value,
    r: Value,
    line: usize,
    f: fn(f64, f64) -> f64,
) -> Exec<Value> {
    let (a, b) = numbers(l, r, line)?;
    Ok(Value::Number(f(a, b)))
}

fn compare(
    l: Value,
    r: Value,
    line: usize,
    f: fn(f64, f64) -> bool,
) -> Exec<Value> {
    let (a, b) = numbers(l, r, line)?;
    Ok(Value::Bool(f(a, b)))
}

fn undefined(name: &Token) -> Flow {
    err(
        name.line,
        &format!("Variable '{}' is not defined.", name.lexeme),
    )
}

fn err(line: usize, message: &str) -> Flow {
    Flow::Error(RuntimeError {
        line,
        message: message.to_string(),
    })
}
