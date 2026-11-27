use std::{io, ops::Deref, panic, rc::Rc};

use crate::value::*;

pub enum EntryValue {
    Call(Value),
    ListReentry(Value, Vec<Value>, Value, usize),
}

pub enum ExitValue {
    ListCallback(Value, Vec<Value>, Value, usize),
    Done(Value),
}

pub fn builtin_print(e: EntryValue) -> ExitValue {
    if let EntryValue::Call(Value::Ref(i)) = e
        && let Value::List(s) = Rc::deref(&i)
    {
        s.iter()
            .map(|v| match v {
                Value::Int(n) => *n as u8 as char,
                _ => panic!(),
            })
            .for_each(|c| print!("{}", c))
    }
    ExitValue::Done(Value::Int(0))
}

pub fn builtin_println(e: EntryValue) -> ExitValue {
    if let EntryValue::Call(Value::Ref(i)) = e
        && let Value::List(s) = Rc::deref(&i)
    {
        s.iter()
            .map(|v| match v {
                Value::Int(n) => *n as u8 as char,
                _ => panic!(),
            })
            .for_each(|c| print!("{}", c))
    }
    println!();
    ExitValue::Done(Value::Int(0))
}

pub fn builtin_readline(_: EntryValue) -> ExitValue {
    let mut line = String::new();
    let _ = io::stdin().read_line(&mut line);

    if line.ends_with('\n') {
        line.pop();
        if line.ends_with('\r') {
            line.pop();
        }
    }

    let res = Value::List(line.bytes().map(|b| Value::Int(b as i64)).collect());

    ExitValue::Done(Value::Ref(Rc::new(res)))
}

pub fn builtin_itoa(e: EntryValue) -> ExitValue {
    let EntryValue::Call(Value::Int(i)) = e else {
        panic!()
    };

    let res = str_to_val(&i.to_string());

    ExitValue::Done(Value::Ref(Rc::new(res)))
}

pub fn builtin_ftoa(e: EntryValue) -> ExitValue {
    let EntryValue::Call(Value::Float(f)) = e else {
        panic!()
    };

    let res = str_to_val(&f.to_string());
    ExitValue::Done(Value::Ref(Rc::new(res)))
}

pub fn builtin_ftoi(e: EntryValue) -> ExitValue {
    let EntryValue::Call(Value::Float(f)) = e else {
        panic!()
    };

    ExitValue::Done(Value::Int(f as i64))
}

pub fn builtin_atoi(e: EntryValue) -> ExitValue {
    let EntryValue::Call(s) = e else { panic!() };

    let s = val_to_str(&s);
    ExitValue::Done(Value::Int(str::parse::<i64>(&s).unwrap_or(0i64)))
}

pub fn builtin_itof(e: EntryValue) -> ExitValue {
    let EntryValue::Call(Value::Int(i)) = e else {
        panic!()
    };

    ExitValue::Done(Value::Float(i as f64))
}

pub fn builtin_rand(_: EntryValue) -> ExitValue {
    ExitValue::Done(Value::Float(rand::random::<f64>()))
}

pub fn builtin_list(status: EntryValue) -> ExitValue {
    if let EntryValue::Call(Value::Ref(i)) = status {
        if let Value::Tuple(vs) = Rc::deref(&i)
            && let Value::Int(i) = vs[1]
        {
            if i == 0 {
                ExitValue::Done(Value::Ref(Rc::new(Value::List(vec![]))))
            } else {
                ExitValue::ListCallback(
                    Value::Int(0),
                    Vec::with_capacity(i as usize),
                    vs[0].clone(),
                    i as usize,
                )
            }
        } else {
            panic!()
        }
    } else if let EntryValue::ListReentry(v, mut acc, f, len) = status {
        acc.push(v);
        if acc.len() == len {
            ExitValue::Done(Value::Ref(Rc::new(Value::List(acc))))
        } else {
            ExitValue::ListCallback(Value::Int(acc.len() as i64), acc, f, len)
        }
    } else {
        panic!()
    }
}

pub fn builtin_len(status: EntryValue) -> ExitValue {
    if let EntryValue::Call(Value::Ref(r)) = status
        && let Value::List(vs) = Rc::deref(&r)
    {
        ExitValue::Done(Value::Int(vs.len() as i64))
    } else {
        panic!()
    }
}

pub const NUM_BUILTINS: usize = 11;

pub fn get_builtin(i: usize) -> fn(EntryValue) -> ExitValue {
    let builtins = [
        builtin_print,
        builtin_println,
        builtin_readline,
        builtin_itoa,
        builtin_ftoa,
        builtin_ftoi,
        builtin_itof,
        builtin_atoi,
        builtin_rand,
        builtin_list,
        builtin_len,
    ];
    return builtins[i];
}

#[cfg(test)]
mod tests {
    use super::{EntryValue, ExitValue, builtin_atoi, builtin_len};
    use crate::value::Value;
    use std::rc::Rc;

    fn list(items: Vec<Value>) -> Value {
        Value::Ref(Rc::new(Value::List(items)))
    }

    #[test]
    fn len_returns_list_length() {
        let arg = list(vec![Value::Int(1), Value::Int(2), Value::Int(3)]);
        match builtin_len(EntryValue::Call(arg)) {
            ExitValue::Done(Value::Int(3)) => (),
            _ => panic!("len should return the list length"),
        }
    }

    #[test]
    fn len_of_empty_list_is_zero() {
        match builtin_len(EntryValue::Call(list(vec![]))) {
            ExitValue::Done(Value::Int(0)) => (),
            _ => panic!("len of an empty list should be zero"),
        }
    }

    #[test]
    fn atoi_parses_ref_list() {
        let arg = list(vec![Value::Int(b'4' as i64), Value::Int(b'2' as i64)]);
        match builtin_atoi(EntryValue::Call(arg)) {
            ExitValue::Done(Value::Int(42)) => (),
            _ => panic!("atoi should parse a character list"),
        }
    }

    #[test]
    fn atoi_returns_zero_for_invalid_input() {
        let arg = list(vec![Value::Int(b'x' as i64)]);
        match builtin_atoi(EntryValue::Call(arg)) {
            ExitValue::Done(Value::Int(0)) => (),
            _ => panic!("atoi should return 0 for invalid input"),
        }
    }
}
