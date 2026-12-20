use std::borrow::Cow;
use std::fmt::Debug;

use chrono::Datelike;
use chrono::NaiveDate;

use crate::codebase_functions::CodebaseFunction as F;
use crate::parser::{BinaryOp, Expression, ParseTree, UnaryOp};

#[derive(Debug, Clone, PartialEq)]
pub enum Error {
    FieldNotFound(String),
    InvalidUnaryOp(UnaryOp),
    InvalidArguments(F, String),
    DateParseError(String),
    FloatParseError(String),
    DateAdditionOverflow,
    DateSubtractionOverflow,
    IncompatibleBinaryOp(BinaryOp, String),
    UnknownFunction(String),
    EmptyTree,
    Other(String),
}

#[derive(Clone)]
pub enum Value {
    // FixedLenStr is needed because fixed-length fields only compare the first n characters of the right side, where n is the field length
    // String literals on the left side of an expression are treated as fixed-length strings unless modified by functions like LEFT, TRIM, etc.
    FixedLenStr(String, usize, bool /*trimmed*/),
    Str(String),
    Bool(bool),
    Number(f64, bool), //value, is_field_value; the is_field_value determines if it is a raw field value and thus type 'N' instead of 'n'
    Date(Option<NaiveDate>),
    DateParseError(String), // this is used to indicate a date parsing error but to match codebase, we treat it as julian day zero for equations
    Blob(Vec<u8>),
    Null,
}

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            // A trimmed blank is a NUL (see below), which no untrimmed value starts with:
            //  `ID = TRIM(' ')` is false whatever ID holds
            (Self::FixedLenStr(_, l_len, false), Self::FixedLenStr(r, r_len, true))
            | (Self::FixedLenStr(r, r_len, true), Self::FixedLenStr(_, l_len, false))
                if r.is_empty() && *r_len > 0 && *l_len > 0 =>
            {
                false
            }
            (
                Self::FixedLenStr(l, _, _) | Self::Str(l),
                Self::FixedLenStr(r, _, _) | Self::Str(r),
            ) if r.is_empty() => {
                //codebase quirk: a starts-with with a blank string would always be true, but it's not. it doesn't use starts-with in this scenario
                cmp(l.as_str(), r, &BinaryOp::Eq)
            }
            // A trim leaves NULs where it removed blanks, so an all-blank value trimmed to nothing
            //  (`TRIM(' ')`, or a blank field's TRIM) starts with a NUL, which only an empty
            //  trimmed value matches: `TRIM(' ') = TRIM(x)` is a blank test, as it is the other way round
            (Self::FixedLenStr(l, l_len, true), Self::FixedLenStr(r, _, _) | Self::Str(r))
                if l.is_empty() && *l_len > 0 =>
            {
                r.is_empty()
            }
            (Self::FixedLenStr(l, l_len, _), Self::FixedLenStr(r, _, _) | Self::Str(r)) => {
                let l_adjusted = with_len(l, r.len()); //trims l to the length of r,effectively turning it into a starts-with
                //pad them both out now to the len of l (or trim if for some reason it's longer)
                //now they are both the same length but it's still in the pattern of l starts-with r
                let l_adjusted = with_len(&l_adjusted, *l_len);
                let r_adjusted = with_len(r, *l_len);
                cmp(&l_adjusted, &r_adjusted, &BinaryOp::Eq)
            }
            (Self::Str(l), Self::Str(r) | Self::FixedLenStr(r, _, _)) => l.starts_with(r),
            (Self::Bool(l), Self::Bool(r)) => l == r,
            (Self::Number(l, _), Self::Number(r, _)) => l == r,
            (Self::Date(l), Self::Date(r)) => l == r,
            (Self::DateParseError(l), Self::DateParseError(r)) => l == r,
            (Self::Blob(l), Self::Blob(r)) => l == r,
            (Self::Null, Self::Null) => true,
            _ => false,
        }
    }
}

impl Debug for Value {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Value::FixedLenStr(s, len, _) => {
                write!(
                    f,
                    "FixedLenFieldString: '{}', Length: {}",
                    s.replace('\'', "''"),
                    len
                )
            }
            Value::Str(s) => write!(f, "String: '{}'", s.replace('\'', "''")),
            Value::Bool(b) => write!(f, "Boolean: {}", if *b { ".T." } else { ".F." }),
            Value::Number(n, _) => write!(f, "Number: {}", n),
            Value::Date(d) => write!(
                f,
                "Date: {}",
                d.map_or_else(|| "NULL".to_string(), |f| f.format("%Y-%m-%d").to_string())
            ),
            Value::DateParseError(s) => write!(f, "DateParseError: {}", s),
            Value::Blob(b) => write!(f, "BLOB({:?})", b),
            Value::Null => write!(f, ".NULL."),
        }
    }
}

pub type FieldValueGetter<'a> = &'a dyn Fn(Option<&str>, &str) -> Option<Value>;
pub type CustomFunctions<'a> = &'a dyn Fn(&str) -> Option<Result<Value, String>>;

/// Evaluate a [ParseTree].
pub fn evaluate(
    tree: &ParseTree,
    get: FieldValueGetter,
    custom_functions: CustomFunctions,
) -> Result<Value, Error> {
    let root = tree.get_root().ok_or(Error::EmptyTree)?;
    evaluate_expr(root, tree, get, custom_functions)
}

/// Evaluate a particular [Expression] within a [ParseTree].
pub fn evaluate_expr(
    expr: &Expression,
    tree: &ParseTree,
    get: FieldValueGetter,
    custom_functions: CustomFunctions,
) -> Result<Value, Error> {
    #[derive(Debug)]
    enum EvalState<'a> {
        Expr(&'a Expression<'a>),
        Unary {
            op: UnaryOp,
        },
        BinaryLeft {
            op: BinaryOp,
            rhs: &'a Expression<'a>,
        },
        BinaryRight {
            op: BinaryOp,
            left: Value,
        },
        Function {
            name: &'a F,
            args: std::slice::Iter<'a, crate::parser::ExpressionId>,
            collected: Vec<Value>,
            total: usize,
        },
    }

    let mut stack: Vec<EvalState> = vec![EvalState::Expr(expr)];
    let mut results: Vec<Value> = vec![];

    while let Some(state) = stack.pop() {
        match state {
            EvalState::Expr(e) => match e {
                Expression::BoolLiteral(b) => results.push(Value::Bool(*b)),

                Expression::NumberLiteral(s) if s == b"." => {
                    results.push(Value::Number(0.0, false))
                }
                Expression::NumberLiteral(s) => results.push(
                    std::str::from_utf8(s)
                        .map_err(|e| Error::FloatParseError(e.to_string()))?
                        .parse::<f64>()
                        .map(|v| Value::Number(v, false))
                        .map_err(|e| Error::FloatParseError(e.to_string()))?,
                ),

                Expression::StringLiteral(s) => {
                    // string literals are treated as fixed length strings unless modified by functions like LEFT, TRIM, etc.
                    let s_str = std::str::from_utf8(s).map_err(|e| Error::Other(e.to_string()))?;
                    results.push(Value::FixedLenStr(s_str.to_string(), s_str.len(), false))
                }

                Expression::Field { alias, name, .. } => {
                    let name_str =
                        std::str::from_utf8(name).map_err(|e| Error::Other(e.to_string()))?;
                    let alias_str = alias.map(|a| std::str::from_utf8(a).ok()).flatten();
                    match get(alias_str, name_str) {
                        Some(Value::FixedLenStr(s, len, _)) => {
                            let padded = if s.len() < len {
                                let mut padded = s.to_string();
                                padded.extend(std::iter::repeat_n(' ', len - s.len()));
                                padded
                            } else {
                                s.chars().take(len).collect()
                            };
                            results.push(Value::FixedLenStr(padded, len, false))
                        }
                        Some(v) => results.push(v),
                        None => return Err(Error::FieldNotFound(name_str.to_string())),
                    }
                }

                Expression::UnaryOperator(op, expr) => {
                    stack.push(EvalState::Unary { op: *op });
                    stack.push(EvalState::Expr(tree.get_expr_unchecked(*expr)));
                }

                Expression::BinaryOperator(lhs, op, rhs) => {
                    stack.push(EvalState::BinaryLeft {
                        op: *op,
                        rhs: tree.get_expr_unchecked(*rhs),
                    });
                    stack.push(EvalState::Expr(tree.get_expr_unchecked(*lhs)));
                }
                Expression::Sequence(args, op) => {
                    // Get the actual argument expressions from the tree
                    let arg_exprs = tree.get_args(args);
                    if arg_exprs.is_empty() {
                        return Err(Error::Other("Empty sequence".to_string()));
                    }

                    // Evaluate the whole expression and push it to the stack
                    let first_expr = tree.get_expr_unchecked(arg_exprs[0]);
                    let mut accum = evaluate_expr(first_expr, tree, get, custom_functions)?;
                    for &expr_id in &arg_exprs[1..] {
                        let expr = tree.get_expr_unchecked(expr_id);
                        let e = evaluate_expr(expr, tree, get, custom_functions)?;
                        accum = eval_binary_op(op, accum, e)?;
                    }
                    results.push(accum);
                }

                Expression::FunctionCall { name, args } => {
                    let arg_exprs = tree.get_args(args);
                    stack.push(EvalState::Function {
                        name,
                        args: arg_exprs.iter(),
                        collected: vec![],
                        total: arg_exprs.len(),
                    });
                }
            },

            EvalState::Unary { op } => {
                let val = results.pop().unwrap();
                let result = match (op, val) {
                    (UnaryOp::Not, Value::Bool(b)) => Value::Bool(!b),
                    (UnaryOp::Neg, Value::Number(n, _)) => Value::Number(-n, false),
                    _ => return Err(Error::InvalidUnaryOp(op)),
                };
                results.push(result);
            }

            EvalState::BinaryLeft { op, rhs } => {
                let left = results.pop().unwrap();
                stack.push(EvalState::BinaryRight { op, left });
                stack.push(EvalState::Expr(rhs));
            }

            EvalState::BinaryRight { op, left } => {
                let right = results.pop().unwrap();
                results.push(eval_binary_op(&op, left, right)?);
            }

            EvalState::Function {
                name,
                mut args,
                mut collected,
                total,
            } => {
                if let Some(next) = args.next() {
                    // Push back function call with updated state
                    stack.push(EvalState::Function {
                        name,
                        args,
                        collected,
                        total,
                    });
                    stack.push(EvalState::Expr(tree.get_expr_unchecked(*next)));
                } else {
                    // All args evaluated, now apply function
                    for _ in 0..total {
                        collected.push(results.pop().unwrap());
                    }
                    collected.reverse(); // restore original order

                    let result = eval_function(name, &collected, get, custom_functions)?;
                    results.push(result);
                }
            }
        }
    }

    assert_eq!(results.len(), 1);

    match results.pop().unwrap() {
        Value::DateParseError(err) => Err(Error::DateParseError(err)), // we allow DateParseError as a value for use within the expressions but it should not be passed back to the caller
        r => Ok(r),
    }
}

fn eval_function(
    name: &F,
    args: &[Value],
    get: FieldValueGetter,
    custom_functions: CustomFunctions,
) -> Result<Value, Error> {
    match name {
        F::LTRIM => match args {
            [Value::Str(s)] => Ok(Value::Str(s.trim_start().to_string())),
            [Value::FixedLenStr(s, len, _)] => {
                Ok(Value::FixedLenStr(s.trim_start().to_string(), *len, true))
            } // we keep the len even when trimming. EBMS expects trim("     ") + trim("     ") to have a length of ten
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "LTRIM expects a single string argument".to_string(),
            )),
        },

        F::TRIM | F::RTRIM => match args {
            [Value::Str(s)] => Ok(Value::Str(s.trim_end().to_string())),
            [Value::FixedLenStr(s, len, _)] => {
                Ok(Value::FixedLenStr(s.trim_end().to_string(), *len, true))
            } // we keep the len even when trimming. EBMS expects trim("     ") + trim("     ") to have a length of ten
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "TRIM/RTRIM expects a single string argument".to_string(),
            )),
        },

        F::ALLTRIM => match args {
            [Value::Str(s)] => Ok(Value::Str(s.trim().to_string())),
            [Value::FixedLenStr(s, len, _)] => {
                Ok(Value::FixedLenStr(s.trim().to_string(), *len, true))
            } // we keep the len even when trimming. EBMS expects trim("     ") + trim("     ") to have a length of ten
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "ALLTRIM expects a single string argument".to_string(),
            )),
        },

        F::CHR => match args {
            [Value::Number(n, _)] => {
                let ch = (*n as u8) as char;
                Ok(Value::Str(ch.to_string()))
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "CHR expects a single numeric argument".to_string(),
            )),
        },

        F::CTOD | F::STOD => match args {
            [Value::Str(s) | Value::FixedLenStr(s, _, _)] => {
                if s.trim().is_empty() {
                    Ok(Value::Date(None))
                } else if s.len() != 8 {
                    Ok(Value::DateParseError(s.to_string()))
                } else {
                    let parse = match name {
                        F::CTOD => {
                            let b = s.as_bytes();
                            let fmt = match (b[0], b[3]) {
                                (b' ', b' ') => " %m/ %d/%y",
                                (b' ', _) => " %m/%d/%y",
                                (_, b' ') => "%m/ %d/%y",
                                _ => "%m/%d/%y",
                            };
                            NaiveDate::parse_from_str(s, fmt)
                        }
                        F::STOD => {
                            let cow = if s.len() == 8 {
                                let mut b = s.as_bytes().to_vec();
                                if b[4] == b' ' {
                                    b[4] = b'0';
                                }
                                if b[7] == b' ' {
                                    b[7] = b'0';
                                }
                                Cow::Owned(String::from_utf8(b).unwrap())
                            } else {
                                Cow::Borrowed(s)
                            };
                            NaiveDate::parse_from_str(&cow, "%Y%m%d")
                        }
                        _ => unreachable!(),
                    };

                    match parse {
                        Ok(date) => Ok(Value::Date(Some(date))),
                        Err(_) => Ok(Value::DateParseError(s.to_string())),
                    }
                }
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "CTOD expects a single string argument".to_string(),
            )),
        },

        F::DTOC | F::DTOS => {
            // DTOC(x, 1) is equivalent to DTOS(x)
            let is_dtos = name == &F::DTOS || args.len() == 2;
            match args {
                [Value::Date(d)] | [Value::Date(d), _] => {
                    let (fmt, len) = if is_dtos {
                        ("%Y%m%d", 8)
                    } else {
                        ("%m/%d/%y", 10)
                    };
                    let text = match d {
                        Some(date) => date.format(fmt).to_string(),
                        None => " ".repeat(len),
                    };
                    Ok(Value::FixedLenStr(text, len, false))
                }
                [Value::Null] | [Value::Null, _] => {
                    let len: usize = if is_dtos { 8 } else { 10 };
                    Ok(Value::FixedLenStr("".to_string(), len, false))
                }
                _ => Err(Error::InvalidArguments(
                    name.clone(),
                    "DTOC expects a date argument".to_string(),
                )),
            }
        }

        F::DAY | F::MONTH | F::YEAR => match args {
            [Value::Date(d)] => match d {
                Some(date) => {
                    let result = match name {
                        F::DAY => date.day() as f64,
                        F::MONTH => date.month() as f64,
                        F::YEAR => date.year() as f64,
                        _ => unreachable!(),
                    };
                    Ok(Value::Number(result, false))
                }
                None => Ok(Value::Number(0.0, false)),
            },
            _ => Err(Error::InvalidArguments(
                name.clone(),
                format!("{:?} expects a date argument", name),
            )),
        },

        F::EMPTY => match args {
            [Value::FixedLenStr(s, _, _) | Value::Str(s)] => Ok(Value::Bool(s.trim().is_empty())),
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "EMPTY expects a single string argument".to_string(),
            )),
        },

        F::LEFT => match args {
            [
                Value::FixedLenStr(s, _, _) | Value::Str(s),
                Value::Number(n, _),
            ] => {
                let n = *n as usize;
                Ok(Value::Str(s.chars().take(n).collect()))
            }
            [Value::Number(v, _), Value::Number(n, _)] => {
                let n = *n as usize;
                Ok(Value::Str(v.to_string().chars().take(n).collect()))
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "LEFT expects (string, number) or (number, number)".to_string(),
            )),
        },

        F::PADL => match args {
            [
                Value::Str(s) | Value::FixedLenStr(s, _, _),
                Value::Number(n, _),
            ] => {
                let n = *n as usize;
                let mut padded = s.chars().take(n).collect::<String>();
                if padded.len() < n {
                    padded.extend(std::iter::repeat_n(' ', n - padded.len()));
                }
                Ok(Value::Str(padded))
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "PADL expects (string, number)".to_string(),
            )),
        },

        F::RIGHT => match args {
            [
                Value::Str(s) | Value::FixedLenStr(s, _, _),
                Value::Number(n, _),
            ] => Ok(Value::Str(right_str_n(s, *n))),
            [Value::Number(v, _), Value::Number(n, _)] => {
                Ok(Value::Str(right_str_n(&v.to_string(), *n)))
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "RIGHT expects (string, number) or (number, number)".to_string(),
            )),
        },

        F::SUBSTR => match args {
            [
                Value::FixedLenStr(s, _, _) | Value::Str(s),
                Value::Number(start, _),
                Value::Number(len, _),
            ] => {
                let start = (*start as usize).saturating_sub(1);
                let len = *len as usize;
                Ok(Value::Str(s.chars().skip(start).take(len).collect()))
            }
            [
                Value::FixedLenStr(s, _, _) | Value::Str(s),
                Value::Number(start, _),
            ] => {
                let start = (*start as usize).saturating_sub(1);
                Ok(Value::Str(s.chars().skip(start).collect()))
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "SUBSTR expects (string, start, length)".to_string(),
            )),
        },

        F::UPPER => match args {
            [Value::FixedLenStr(s, len, trimmed)] => {
                Ok(Value::FixedLenStr(s.to_uppercase(), *len, *trimmed))
            }
            [Value::Str(s)] => Ok(Value::Str(s.to_uppercase())),
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "UPPER expects a single string argument".to_string(),
            )),
        },

        F::STR => match args {
            // DBASE defaults: https://www.dbase.com/downloads/dBLLanguageReference2.6.pdf
            [Value::Number(n, _)] => evaluate_str(*n, 10.0, 0.0),
            [Value::Number(n, _), Value::Number(len, _)] => evaluate_str(*n, *len, 0.0),
            [
                Value::Number(n, _),
                Value::Number(len, _),
                Value::Number(dec, _),
            ] => evaluate_str(*n, *len, *dec),
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "STR expects (number, [len], [dec])".to_string(),
            )),
        },

        F::VAL => match args {
            [Value::FixedLenStr(s, _, _) | Value::Str(s)] => match s.trim().parse::<f64>() {
                Ok(v) => Ok(Value::Number(v, false)),
                // codebase treats all non-numeric values as 0
                Err(_) => Ok(Value::Number(0.0, false)),
            },
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "VAL expects a string".to_string(),
            )),
        },

        F::DATE => Ok(Value::Date(Some(chrono::Local::now().naive_local().date()))),
        F::TIME => {
            let now = chrono::Local::now().time();
            Ok(Value::FixedLenStr(
                now.format("%H:%M:%S").to_string(),
                8,
                true,
            ))
        }

        F::IIF => match args {
            [Value::Bool(cond), when_true, when_false] => {
                let chosen = if *cond { when_true } else { when_false };
                let value = match (when_true, when_false) {
                    (
                        Value::FixedLenStr(str_true, len_true, trimmed_l),
                        Value::FixedLenStr(str_false, len_false, trimmed_r),
                    ) => {
                        let max_len = *len_true.max(len_false); //get the max of the two because the length shouldn't depend on the values
                        let mut str_value = if *cond {
                            str_true.clone()
                        } else {
                            str_false.clone()
                        };
                        if str_value.len() < max_len {
                            str_value.extend(std::iter::repeat_n(' ', max_len - str_value.len()));
                        }
                        Value::FixedLenStr(str_value, max_len, *trimmed_l || *trimmed_r)
                    }
                    _ => chosen.clone(),
                };
                Ok(value)
            }
            _ => Err(Error::InvalidArguments(
                name.clone(),
                "IIF expects (boolean, true, false)".to_string(),
            )),
        },

        // DELETED() => __deleted
        F::DELETED => Ok(get(None, "__deleted").unwrap_or(Value::Bool(false))),

        F::RECNO => Ok(get(None, "RECNO5").unwrap_or(Value::Number(0.0, true))),

        F::Unknown(unknown) => match custom_functions(unknown) {
            Some(Ok(v)) => Ok(v),
            Some(Err(msg)) => Err(Error::Other(msg)),
            None => Err(Error::UnknownFunction(unknown.clone())),
        },
    }
}

fn right_str_n(s: &str, n: f64) -> String {
    let n = n as usize;
    if n >= s.len() {
        s.to_string()
    } else {
        let start = s
            .char_indices()
            .rev()
            .nth(n - 1)
            .expect("already checked n against len")
            .0;

        s[start..].to_string()
    }
}

fn evaluate_str(n: f64, len: f64, dec: f64) -> Result<Value, Error> {
    let len = (len).max(0.0) as usize;
    if len == 0 {
        return Ok(Value::Str(String::new()));
    }

    let mut dec = dec.clamp(0.0, 15.0) as usize;
    if dec > 0 && len <= dec + 1 {
        dec = len.saturating_sub(2); // Allow space for '.', e.g., 2,1 doesn't make sense
    }

    let fmt = format!("{:width$.prec$}", n, width = len, prec = dec);
    Ok(Value::Str(if fmt.len() > len {
        "*".repeat(len)
    } else {
        let text = fmt.trim_end().to_string();
        format!("{:>width$}", text, width = len)
    }))
}

use Value::*;

fn eval_binary_op(op: &BinaryOp, left: Value, right: Value) -> Result<Value, Error> {
    match op {
        BinaryOp::Add => match (left, right) {
            (Value::Number(a, _), Value::Number(b, _)) => Ok(Value::Number(a + b, false)),
            (Value::Date(d), Value::Number(n, false)) => {
                match d {
                    Some(d) => {
                        // Add n days to date
                        let ndays = n as i64;
                        d.checked_add_signed(chrono::Duration::days(ndays))
                            .map(|d| Value::Date(Some(d)))
                            .ok_or(Error::DateAdditionOverflow)
                    }
                    None => Ok(Value::Date(None)), //null + n = null
                }
            }
            (Value::Number(n, _), Value::Date(d)) => {
                match d {
                    Some(d) => {
                        let ndays = n as i64;
                        d.checked_add_signed(chrono::Duration::days(ndays))
                            .map(|d| Value::Date(Some(d)))
                            .ok_or(Error::DateAdditionOverflow)
                    }
                    None => Ok(Value::Date(None)), //n + null = null
                }
            }
            (Value::FixedLenStr(a, len_a, trimmed_l), Value::FixedLenStr(b, len_b, trimmed_r)) => {
                let mut result = a.clone();
                if !trimmed_l && result.len() < len_a {
                    result.extend(std::iter::repeat_n(' ', len_a - result.len()));
                }
                result.push_str(&b);
                Ok(Value::FixedLenStr(
                    result,
                    len_a + len_b,
                    trimmed_l || trimmed_r,
                ))
            }
            (Value::FixedLenStr(a, len_a, trimmed_l), Value::Str(b)) => {
                let mut result = a.clone();
                if !trimmed_l && result.len() < len_a {
                    result.extend(std::iter::repeat_n(' ', len_a - result.len()));
                }
                result.push_str(&b);
                Ok(Value::Str(result))
            }
            (Value::Str(a), Value::FixedLenStr(b, _, _) | Value::Str(b)) => {
                let mut result = a.clone();
                result.push_str(&b);
                Ok(Value::Str(result))
            }
            (l, r) => Err(Error::IncompatibleBinaryOp(
                BinaryOp::Add,
                format!("Incompatible types: {:?} and {:?}", l, r),
            )),
        },
        BinaryOp::Sub => match (left, right) {
            (Value::Number(a, _), Value::Number(b, _)) => Ok(Value::Number(a - b, false)),
            (Value::Date(d), Value::Number(n, _)) => {
                match d {
                    Some(d) => {
                        // Subtract n days from date
                        let ndays = n as i64;
                        d.checked_sub_signed(chrono::Duration::days(ndays))
                            .map(|d| Value::Date(Some(d)))
                            .ok_or(Error::DateSubtractionOverflow)
                    }
                    None => Ok(Value::Date(None)), //null - n = null
                }
            }
            (Value::Date(Some(d1)), Value::Date(Some(d2))) => {
                // Difference in days as float
                let duration = d1.signed_duration_since(d2);
                Ok(Value::Number(duration.num_days() as f64, false))
            }
            (Value::Date(Some(d1)), Value::DateParseError(_) | Value::Date(None)) => {
                // Difference in days as float
                Ok(Value::Number(days_since_jd0(d1) as f64, false))
            }
            (Value::DateParseError(_) | Value::Date(None), Value::Date(Some(d1))) => {
                // Difference in days as float
                Ok(Value::Number(-days_since_jd0(d1) as f64, false))
            }
            (
                Value::DateParseError(_) | Value::Date(None),
                Value::DateParseError(_) | Value::Date(None),
            ) => Ok(Value::Number(0.0, false)),
            _ => Err(Error::IncompatibleBinaryOp(
                BinaryOp::Sub,
                "Incompatible types".to_string(),
            )),
        },
        BinaryOp::Mul => match (left, right) {
            (Number(a, _), Number(b, _)) => Ok(Number(a * b, false)),
            _ => Err(Error::IncompatibleBinaryOp(
                BinaryOp::Mul,
                "Incompatible types".to_string(),
            )),
        },
        BinaryOp::Div => match (left, right) {
            (Number(_, _), Number(0.0, _)) => Ok(Number(f64::NAN, false)),
            (Number(a, _), Number(b, _)) => Ok(Number(a / b, false)),
            _ => Err(Error::IncompatibleBinaryOp(
                BinaryOp::Div,
                "Incompatible types".to_string(),
            )),
        },

        BinaryOp::Exp => match (left, right) {
            (Number(a, _), Number(b, _)) => Ok(Number(a.powf(b), false)),
            _ => Err(Error::IncompatibleBinaryOp(
                BinaryOp::Exp,
                "Incompatible types".to_string(),
            )),
        },

        BinaryOp::Eq => Ok(Bool(left == right)),
        BinaryOp::Ne => Ok(Bool(left != right)),

        BinaryOp::Lt | BinaryOp::Le | BinaryOp::Gt | BinaryOp::Ge => match (left, right) {
            (Number(a, _), Number(b, _)) => Ok(Bool(cmp(a, b, op))),
            (FixedLenStr(a, a_len, _), FixedLenStr(b, _, _) | Str(b)) => {
                let a_adjusted = with_len(&a, a_len);
                let b_adjusted = with_len(&b, a_len);
                Ok(Bool(cmp(&a_adjusted, &b_adjusted, op)))
            }
            (Str(a), FixedLenStr(b, _, _) | Str(b)) => Ok(Bool(cmp(&a, &b, op))),
            (Date(a), Date(b)) => Ok(Bool(cmp(&a, &b, op))),
            _ => Err(Error::IncompatibleBinaryOp(
                *op,
                "Incompatible types".to_string(),
            )),
        },

        BinaryOp::Contain => match (left, right) {
            (
                FixedLenStr(needle, _, _) | Str(needle),
                FixedLenStr(haystack, _, _) | Str(haystack),
            ) => Ok(Bool(haystack.contains(&needle))),
            _ => Err(Error::IncompatibleBinaryOp(
                BinaryOp::Contain,
                "Contain requires string operands".to_string(),
            )),
        },

        BinaryOp::And => {
            let left_bool = match left {
                Value::Bool(b) => b,
                _ => {
                    return Err(Error::IncompatibleBinaryOp(
                        BinaryOp::And,
                        "Expected boolean operands".to_string(),
                    ));
                }
            };
            let right_bool = match right {
                Value::Bool(b) => b,
                _ => {
                    return Err(Error::IncompatibleBinaryOp(
                        BinaryOp::And,
                        "Expected boolean operands".to_string(),
                    ));
                }
            };
            Ok(Value::Bool(left_bool && right_bool))
        }

        BinaryOp::Or => {
            let left_bool = match left {
                Value::Bool(b) => b,
                Value::Number(n, _) => n != 0.0,
                _ => {
                    return Err(Error::IncompatibleBinaryOp(
                        BinaryOp::Or,
                        "Expected boolean or numeric operands".to_string(),
                    ));
                }
            };
            let right_bool = match right {
                Value::Bool(b) => b,
                Value::Number(n, _) => n != 0.0,
                _ => {
                    return Err(Error::IncompatibleBinaryOp(
                        BinaryOp::Or,
                        "Expected boolean or numeric operands".to_string(),
                    ));
                }
            };
            Ok(Value::Bool(left_bool || right_bool))
        }
    }
}

fn cmp<T: PartialOrd + PartialEq>(left: T, right: T, op: &BinaryOp) -> bool {
    match op {
        BinaryOp::Eq => left == right,
        BinaryOp::Ne => left != right,
        BinaryOp::Lt => left < right,
        BinaryOp::Le => left <= right,
        BinaryOp::Gt => left > right,
        BinaryOp::Ge => left >= right,
        op => panic!("Unexpected comparison operator: {:?}", op),
    }
}

fn with_len<'s>(s: &'s str, len: usize) -> Cow<'s, str> {
    let char_count = len.min(s.chars().count());
    match s.char_indices().nth(char_count) {
        Some((i, _)) => Cow::Borrowed(&s[..i]), //slice down the string if it's too long
        None => {
            //pad it if it's too short
            if s.chars().count() < len {
                let mut padded = s.to_string();
                padded.extend(std::iter::repeat_n(' ', len - padded.chars().count()));
                Cow::Owned(padded)
            } else {
                Cow::Borrowed(s)
            }
        }
    }
}

pub fn julian_day(year: i32, month: u32, day: u32) -> i32 {
    // Julian day calculation (Fliegel & Van Flandern algorithm)
    let a = (14 - month as i32) / 12;
    let y = year + 4800 - a;
    let m = month as i32 + 12 * a - 3;
    day as i32 + ((153 * m + 2) / 5) + 365 * y + y / 4 - y / 100 + y / 400 - 32045
}

fn days_since_jd0(date: NaiveDate) -> i32 {
    julian_day(date.year(), date.month(), date.day()) + 1
}

#[cfg(test)]
mod tests {
    use crate::evaluate::Error::InvalidArguments;

    use super::*;

    const TRUE: Result<Value, Error> = Result::Ok(Value::Bool(true));

    fn eval(expr: &str) -> Result<Value, Error> {
        let value_lookup = |_: Option<&str>, _: &str| -> Option<Value> { None };
        let custom_functions = |_: &str| None;
        match crate::parser::parse(expr) {
            Ok(tree) => evaluate(&tree, &value_lookup, &custom_functions),
            Err(e) => Err(Error::Other(format!("{e}"))),
        }
    }

    // Asserts if the expression does not produce an error
    macro_rules! assert_any_err {
        ($expr:expr) => {
            if let Ok(v) = eval($expr) {
                panic!("Expected an error, got {v:?}");
            }
        };
    }

    #[test]
    fn optional_digits() {
        // Trailing digits NOT optional
        assert_any_err!("1. + 2 = 3.00");

        // Leading digits optional
        assert_eq!(eval(".1 + 0.1 = 000.2"), TRUE);

        // All digits optional!
        // 0.0 + 0.0 = 0.0
        //assert_eq!(eval(".+.=."), TRUE);
    }

    /*
    // This does not pass due to numeric precision issues with f64
    //TODO: implement using decimal type and uncomment; KOB-78
    #[test]
    fn precision() {
        assert_eq!(eval(".1 + 0.2"), Ok(Value::Number(0.3, false)));
        assert_eq!(eval(".1 + 0.2 = 000.3"), TRUE);
    }
    */

    #[test]
    fn multiple_signs() {
        assert_eq!(eval("-2"), Ok(Value::Number(-2.0, false)));
        // Not allowed to stack signs; Codebase actually allows this but only
        //  because it's doing something very unexpected
        assert_any_err!("--2"); // CB evals this to -2
        assert_any_err!("---2"); // CB evals this to 2
        assert_any_err!("-+-2"); // CB evals this to -2
    }

    #[test]
    fn implicit_number() {
        // Codebase evaluates these to 0, now an error
        assert_any_err!("-");
        assert_any_err!("+");
    }

    #[test]
    fn ambiguous_dots() {
        // This is fine because a decimal place requires trailing digits
        assert_eq!(eval("1=1.and.1=1"), TRUE);
    }

    #[test]
    fn addition_or_sign() {
        assert_eq!(eval("7+1=8"), TRUE);
    }

    #[test]
    fn substr_test_with_1() {
        assert_eq!(
            eval("SUBSTR('TEST', 1, 2)"),
            Ok(Value::Str("TE".to_string()))
        );
    }

    #[test]
    fn substr_test_with_0() {
        assert_eq!(
            eval("SUBSTR('TEST', 0, 2)"),
            Ok(Value::Str("TE".to_string()))
        );
    }

    #[test]
    fn substr_test_without_len() {
        assert_eq!(eval("SUBSTR('TEST', 3)"), Ok(Value::Str("ST".to_string())));
    }

    #[test]
    fn val_with_numeric() {
        assert_eq!(eval("VAL('1')"), Ok(Value::Number(1.0, false)));
        assert_eq!(eval("VAL('-1.3')"), Ok(Value::Number(-1.3, false)));
        assert_eq!(eval("VAL('1e6')"), Ok(Value::Number(1e6, false)));
        assert_eq!(eval("VAL('+123')"), Ok(Value::Number(123.0, false)));
        assert_eq!(eval("VAL('AR')"), Ok(Value::Number(0.0, false)));
        assert_eq!(
            eval("VAL(1)"),
            Err(InvalidArguments(F::VAL, "VAL expects a string".to_string()))
        );
    }

    #[test]
    fn spaces_in_dates_test() {
        //to deal with this type of expression: left(dtos(stod("20260501")),4)+str(val(substr(dtos(stod("20260501")),5,2))+1,2,0)+"01"))
        let expected = Ok(Value::Date(Some(
            chrono::NaiveDate::from_ymd_opt(2026, 6, 1).unwrap(),
        )));
        assert_eq!(eval(r#"stod("20260601")"#), expected);
        assert_eq!(eval(r#"stod("2026 601")"#), expected);
        assert_eq!(eval(r#"stod("2026 6 1")"#), expected);
        assert_eq!(eval(r#"stod("202606 1")"#), expected);
        assert_eq!(eval(r#"ctod("06/01/26")"#), expected);
        assert_eq!(eval(r#"ctod(" 6/ 1/26")"#), expected);
    }

    #[test]
    fn str_defaults() {
        assert_eq!(
            eval(r#"STR(1)"#),
            Ok(Value::FixedLenStr("         1".to_string(), 10, false))
        );
        assert_eq!(
            eval(r#"STR(1, 10)"#),
            Ok(Value::FixedLenStr("         1".to_string(), 10, false))
        );
        assert_eq!(
            eval(r#"STR(1, 10, 0)"#),
            Ok(Value::FixedLenStr("         1".to_string(), 10, false))
        );
        assert_eq!(
            eval(r#"STR(1, 10, 1)"#),
            Ok(Value::FixedLenStr("       1.0".to_string(), 10, false))
        );
        assert_eq!(
            eval(r#"STR(1, 9, 0)"#),
            Ok(Value::FixedLenStr("        1".to_string(), 9, false))
        );
        assert_eq!(
            eval(r#"STR(1, 9, 1)"#),
            Ok(Value::FixedLenStr("      1.0".to_string(), 9, false))
        );
    }

    #[test]
    fn if_else_with_trim() {
        assert_eq!(
            eval(r#"iif(.t.,'', '.' + ALLTRIM('  '))"#),
            Ok(Value::FixedLenStr("   ".to_string(), 3, false)) // should be the longest possible length
        );
    }

    /// A trim compared with a trimmed blank tests for blank, in either order (checked
    ///  against CodeBase): the trim leaves NULs, not blanks, where it removed them
    #[test]
    fn trim_blank_test_either_order() {
        for (expr, expected) in [
            ("TRIM('  AB  ') = TRIM(' ')", false),
            ("TRIM(' ') = TRIM('  AB  ')", false),
            ("TRIM(' ') <> TRIM('  AB  ')", true),
            ("TRIM(' ') = TRIM('     ')", true),
            ("ALLTRIM(' ') = ALLTRIM('  AB')", false),
            ("ALLTRIM('  AB') <> ALLTRIM(' ')", true),
            ("TRIM('    ') = ' '", false),
            // an untrimmed value against a trimmed blank, blank or not
            ("'  AB' = TRIM(' ')", false),
            ("'    ' = TRIM(' ')", false),
            ("ALLTRIM(' ') <> '    '", true),
        ] {
            assert_eq!(eval(expr), Ok(Value::Bool(expected)), "{expr}");
        }
    }

    #[test]
    fn time_fn() {
        // This is a bit tricky to test because it'll return a different time
        //  every time it runs. So, we'll capture the current time...
        let now = chrono::Local::now().time();

        // ...evaluate the expression
        let Value::FixedLenStr(time, 8, true) = eval("time()").expect("a time value") else {
            panic!("a FixedLenStr");
        };

        let parsed = chrono::NaiveTime::parse_from_str(&time, "%H:%M:%S").expect("valid time");

        // ...and make sure that `now` and `parsed` are close
        assert!((parsed - now).abs().num_seconds() < 2);
    }
}
