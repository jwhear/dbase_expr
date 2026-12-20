use std::borrow::Cow;

use crate::{
    codebase_functions::CodebaseFunction,
    parser,
    to_sql::{Printer, PrinterConfig},
    translate::{
        self, Error, Expression, FieldType, SQLTree, TranslationContext,
        postgres::{translate_binary_op, translate_expr as default_translate, translate_fn_call},
    },
};

pub struct TestTranslator;

impl TranslationContext for TestTranslator {
    fn lookup_field(
        &self,
        alias: Option<&str>,
        field: &str,
    ) -> std::result::Result<(Cow<'_, str>, FieldType), String> {
        let field = field.to_string().to_uppercase();
        let field_type = match (alias, field.as_ref()) {
            (_, "A" | "B" | "C") => FieldType::Integer,
            (_, "BINDATAFIELD") => FieldType::MemoBinary,
            (_, "SHIP_DATE") => FieldType::Date,
            (_, "ID") => FieldType::Character(10),
            (_, "L_NAME") => FieldType::Character(20),
            (_, "__DELETED") => FieldType::Logical,
            (Some(alias), _) => panic!("unknown field: {alias}.{field}"),
            (None, _) => panic!("unknown field: {field}"),
        };
        Ok((field.into(), field_type))
    }

    fn translate_expr<'field_lookup, 'parse>(
        &'field_lookup self,
        source: &'parse parser::Expression,
        src_tree: &'parse parser::ParseTree,
        dst_tree: &mut SQLTree<'field_lookup, 'parse>,
    ) -> translate::ExpResult<'field_lookup, 'parse> {
        default_translate(source, src_tree, dst_tree, self)
    }

    fn translate_fn_call<'field_lookup, 'parse>(
        &'field_lookup self,
        name: &'parse CodebaseFunction,
        args: &'parse [parser::ExpressionId],
        src_tree: &'parse parser::ParseTree,
        dst_tree: &mut SQLTree<'field_lookup, 'parse>,
    ) -> translate::ExpResult<'field_lookup, 'parse> {
        let dst_args = translate::postgres::translate_args(args, src_tree, dst_tree, self)?;

        if name == &CodebaseFunction::DTOS {
            let date = dst_args[0].0;
            let fmt = dst_tree.push_expr("YYYYMMDD".into());
            Ok((
                Expression::FunctionCall {
                    name: "cb_date_to_text".into(),
                    args: dst_tree.push_args([date, fmt].into_iter()),
                },
                FieldType::Character(8),
            ))
        } else if let CodebaseFunction::Unknown(name) = name
            && name.eq_ignore_ascii_case("USER")
        {
            Ok((
                translate::Expression::SingleQuoteStringLiteral(Cow::from("my user")),
                FieldType::Memo,
            ))
        } else {
            translate_fn_call(name, args, src_tree, dst_tree, self)
        }
    }

    fn translate_binary_op<'field_lookup, 'parse>(
        &'field_lookup self,
        l: &'parse parser::Expression,
        op: &'parse parser::BinaryOp,
        r: &'parse parser::Expression,
        src_tree: &'parse parser::ParseTree,
        dst_tree: &mut SQLTree<'field_lookup, 'parse>,
    ) -> translate::ExpResult<'field_lookup, 'parse> {
        translate_binary_op(self, l, op, r, src_tree, dst_tree)
    }
}

#[test]
fn field_concat_len_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("ID + L_NAME").unwrap();
    let (_tree, field_type) = cx.translate(&parse_tree).unwrap();
    let FieldType::Character(30) = &field_type else {
        panic!(
            "Expected FieldType::Character(30) field type, got {:?}",
            field_type
        )
    };
}

#[test]
fn field_concat_if_else_len_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("ID + iif(__DELETED,'..', '.')").unwrap();
    let (_, field_type) = cx.translate(&parse_tree).unwrap();
    let FieldType::Character(12) = &field_type else {
        panic!(
            "Expected FieldType::Character(12) field type (length of ID plus max length of if/else), got {:?}",
            field_type
        )
    };

    let parse_tree = parser::parse("ID + iif(__DELETED,'', '.')").unwrap();
    let (_, field_type) = cx.translate(&parse_tree).unwrap();
    let FieldType::Character(11) = &field_type else {
        panic!(
            "Expected FieldType::Character(11) field type (length of ID plus max length of if/else), got {:?}",
            field_type
        )
    };
}

#[test]
fn field_concat_if_else_alltrim_len_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("ID + iif(__DELETED,'', ALLTRIM('.  '))").unwrap();
    let (_, field_type) = cx.translate(&parse_tree).unwrap();
    let FieldType::Character(13) = &field_type else {
        panic!(
            "Expected FieldType::Character(13) field type (length of ID plus max length of if/else), got {:?}",
            field_type
        )
    };
}

#[test]
fn substr_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("substr(ID, 0, 3)").unwrap();
    let (tree, field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");
    let Expression::FunctionCall { name, args } = root else {
        panic!("Expected FunctionCall, got {root:?}")
    };
    assert_eq!(name, &"SUBSTR");
    let args = tree.get_args(args);
    assert_eq!(args.len(), 3);
    assert_eq!(field_type, FieldType::Character(3));
    assert_eq!(
        *tree.get_expr(args[0]).expect("first arg"),
        Expression::Field {
            name: "ID".into(),
            field_type: FieldType::Character(10),
        }
    );
    assert_eq!(
        *tree.get_expr(args[1]).expect("second arg"),
        Expression::NumberLiteral(Cow::from("1"))
    );
    assert_eq!(
        *tree.get_expr(args[2]).expect("third arg"),
        Expression::NumberLiteral(Cow::from("3"))
    );
}

#[test]
fn str_test() {
    let cx = TestTranslator;
    for variation in ["STR(A, 10, 0)", "STR(A, 10)", "STR(A)"] {
        let parse_tree = parser::parse(variation).unwrap();
        let (tree, field_type) = cx.translate(&parse_tree).unwrap();
        let root = tree.get_root().expect("a root node");
        assert_eq!(field_type, FieldType::Character(10));

        let Expression::Iif {
            cond,
            when_true,
            when_false,
        } = root
        else {
            panic!("Expected Iif condition, got {root:?}")
        };

        // length check
        let cond = tree.get_expr_unchecked(*cond);
        let Expression::BinaryOperator(l, op, r, _) = cond else {
            panic!("Expected format string, got {:?}", cond)
        };
        let l = tree.get_expr_unchecked(*l);
        let Expression::FunctionCall {
            name: func_name,
            args,
        } = l
        else {
            panic!("Expected FunctionCall, got {:?}", l)
        };
        assert_eq!(func_name, "LENGTH");
        assert_eq!(args.len(), 1);
        assert_eq!(op, &translate::BinaryOp::Le);
        let r = tree.get_expr_unchecked(*r);
        let Expression::NumberLiteral(len) = r else {
            panic!("Expected number literal, got {:?}", r)
        };
        assert_eq!(len, "10");

        // asterisks when the number is too big for the length
        let when_false = tree.get_expr_unchecked(*when_false);
        let Expression::SingleQuoteStringLiteral(asterisks) = when_false else {
            panic!("Expected format string, got {:?}", when_false)
        };
        assert_eq!(asterisks, "**********");

        // padding string to correct length
        let when_true = tree.get_expr_unchecked(*when_true);
        let Expression::FunctionCall {
            name: func_name,
            args,
        } = when_true
        else {
            panic!("Expected FunctionCall, got {:?}", when_true)
        };
        assert_eq!(func_name, "LPAD");
        let args = tree.get_args(args);
        assert_eq!(args.len(), 3);

        let len = tree.get_expr_unchecked(args[1]);
        let Expression::NumberLiteral(len) = len else {
            panic!("Expected number literal, got {:?}", len)
        };
        assert_eq!(len, "10");

        let pad_char = tree.get_expr_unchecked(args[2]);
        let Expression::SingleQuoteStringLiteral(pad_char) = pad_char else {
            panic!("Expected string literal, got {:?}", pad_char)
        };
        assert_eq!(pad_char, " ");

        // converting the number to characters
        let to_char = tree.get_expr_unchecked(args[0]);
        let Expression::FunctionCall {
            name: func_name,
            args,
        } = to_char
        else {
            panic!("Expected FunctionCall, got {:?}", when_true)
        };
        assert_eq!(func_name, "TO_CHAR");
        let args = tree.get_args(args);
        assert_eq!(args.len(), 2);
        let first = tree.get_expr_unchecked(args[0]);
        let Expression::Field { name, field_type } = first else {
            panic!("Expected Field, got {:?}", first)
        };
        assert_eq!(name, "A");
        assert_eq!(field_type, &FieldType::Integer);
        let second = tree.get_expr_unchecked(args[1]);
        let Expression::SingleQuoteStringLiteral(fmt) = second else {
            panic!("Expected format string, got {:?}", second)
        };
        assert_eq!(fmt, "FM9999999990");

        let as_sql = format!("{}", Printer::new(tree, PrinterConfig::default()));
        let padded_result = "LPAD(TO_CHAR(COALESCE(\"A\", 0),'FM9999999990'),10,' ')";
        assert_eq!(
            as_sql,
            format!(
                "(CASE WHEN LENGTH({padded_result})<=10 THEN {padded_result} ELSE '**********' END)"
            )
        );
    }

    // test a few decimal places and a different length
    let parse_tree = parser::parse("STR(B, 7, 4)").unwrap();
    let (tree, _) = cx.translate(&parse_tree).unwrap();
    let as_sql = format!("{}", Printer::new(tree, PrinterConfig::default()));
    let padded_result = "LPAD(TO_CHAR(COALESCE(\"B\", 0),'FM90.0000'),7,' ')";
    assert_eq!(
        as_sql,
        format!("(CASE WHEN LENGTH({padded_result})<=7 THEN {padded_result} ELSE '*******' END)")
    );

    // dec is capped at 15
    let parse_tree = parser::parse("STR(C, 20, 18)").unwrap();
    let (tree, _) = cx.translate(&parse_tree).unwrap();
    let as_sql = format!("{}", Printer::new(tree, PrinterConfig::default()));
    let padded_result = "LPAD(TO_CHAR(COALESCE(\"C\", 0),'FM9990.000000000000000'),20,' ')";
    assert_eq!(
        as_sql,
        format!(
            "(CASE WHEN LENGTH({padded_result})<=20 THEN {padded_result} ELSE '********************' END)"
        )
    );

    // reduce dec is necessary to allow room for the dot (eg: 4,3 -> 4,2)
    let parse_tree = parser::parse("STR(C, 4, 3)").unwrap();
    let (tree, _) = cx.translate(&parse_tree).unwrap();
    let as_sql = format!("{}", Printer::new(tree, PrinterConfig::default()));
    let padded_result = "LPAD(TO_CHAR(COALESCE(\"C\", 0),'FM0.00'),4,' ')";
    assert_eq!(
        as_sql,
        format!("(CASE WHEN LENGTH({padded_result})<=4 THEN {padded_result} ELSE '****' END)")
    );
}

#[test]
fn empty_string_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("EMPTY(ID)").unwrap();
    let (tree, field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");

    // Expect ID = ''
    let Expression::BinaryOperator(l, op, r, _) = root else {
        panic!("Expected BinaryOperator, got {root:?}")
    };
    assert_eq!(field_type, FieldType::Logical);
    assert_eq!(op, &translate::BinaryOp::Eq);

    let r = tree.get_expr(*r).expect("right side");
    let Expression::SingleQuoteStringLiteral(empty_str) = r else {
        panic!("Expected SingleQuoteStringLiteral, got {r:?}")
    };
    assert_eq!(empty_str, "");

    let Expression::FunctionCall {
        name: func_name,
        args,
    } = tree.get_expr_unchecked(*l)
    else {
        panic!("Expected FunctionCall, got {l:?}")
    };
    assert_eq!(func_name, &"TRIM");

    let args = tree.get_args(args);
    assert_eq!(args.len(), 1);

    let inner = tree.get_expr(args[0]).expect("one arg");
    let Expression::Field { name, field_type } = inner else {
        panic!("Expected Field, got {:?}", inner)
    };
    assert_eq!(name, "ID");
    assert_eq!(field_type, &FieldType::Character(10));
}

#[test]
fn empty_date_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("EMPTY(SHIP_DATE)").unwrap();
    let (tree, field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");

    let Expression::BinaryOperator(l, op, r, _) = root else {
        panic!("Expected BinaryOperator, got {root:?}")
    };
    assert_eq!(field_type, FieldType::Logical);
    assert_eq!(op, &translate::BinaryOp::Eq);
    let r = tree.get_expr_unchecked(*r);
    let Expression::SingleQuoteStringLiteral(coalesce_str) = r else {
        panic!("Expected SingleQuoteStringLiteral, got {r:?}")
    };
    assert_eq!(coalesce_str, "0001-01-01");

    let inner = tree.get_expr_unchecked(*l);
    let Expression::Field { name, field_type } = inner else {
        panic!("Expected Field, got {inner:?}")
    };
    assert_eq!(name, "SHIP_DATE");
    assert_eq!(field_type, &FieldType::Date);
}

#[test]
fn numeric_cast_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("VAL(ID)").unwrap();
    let (tree, field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");
    let Expression::Iif {
        cond,
        when_true,
        when_false,
    } = root
    else {
        panic!("Expected Iif condition, got {root:?}")
    };

    let cond = tree.get_expr_unchecked(*cond);
    let Expression::FunctionCall { name, args } = cond else {
        panic!("Expected FunctionCall, got {cond:?}")
    };
    assert_eq!(name, &"pg_input_is_valid");
    assert_eq!(field_type, FieldType::Numeric { len: 0, dec: 0 });

    let args = tree.get_args(args);
    assert_eq!(args.len(), 2);
    assert_eq!(
        *tree.get_expr_unchecked(args[0]),
        Expression::Field {
            name: "ID".into(),
            field_type: FieldType::Character(10),
        }
    );
    assert_eq!(
        *tree.get_expr_unchecked(args[1]),
        Expression::SingleQuoteStringLiteral(Cow::from("numeric"))
    );

    let when_true = tree.get_expr_unchecked(*when_true);
    let Expression::Cast(field_ref, s) = when_true else {
        panic!("Expected Cast, got {when_true:?}")
    };
    assert_eq!(
        *tree.get_expr_unchecked(*field_ref),
        Expression::Field {
            name: "ID".into(),
            field_type: FieldType::Character(10),
        }
    );
    assert_eq!(s, &"numeric");

    let when_false = tree.get_expr_unchecked(*when_false);
    let Expression::NumberLiteral(s) = when_false else {
        panic!("Expected NumberLiteral, got {when_false:?}")
    };
    assert_eq!(*s, "0");
}

#[test]
fn substr_wrong_params_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("substr(ID)").unwrap();
    match cx.translate(&parse_tree) {
        Err(Error::IncorrectArgCount(func, count)) => {
            assert_eq!(func, "SUBSTR");
            assert_eq!(count, 1);
        }
        Err(e) => panic!("Expected IncorrectArgCount error, got a {e:?}"),
        Ok(_) => panic!("Expected IncorrectArgCount error, got a valid parse"),
    }
}

#[test]
fn substr_replace_0_with_1_test() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("substr(ID, 0, 3)").unwrap();
    let (tree, field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");
    let Expression::FunctionCall { name, args } = root else {
        panic!("Expected FunctionCall, got {root:?}")
    };
    assert_eq!(name, &"SUBSTR");

    let args = tree.get_args(args);
    assert_eq!(args.len(), 3);
    assert_eq!(field_type, FieldType::Character(3));
    assert_eq!(
        *tree.get_expr_unchecked(args[1]),
        Expression::NumberLiteral(Cow::from("1"))
    );
    assert_eq!(
        *tree.get_expr_unchecked(args[2]),
        Expression::NumberLiteral(Cow::from("3"))
    );
}

#[test]
fn parenthesized_number_translate() {
    let cx = TestTranslator;
    let parse_tree = parser::parse("(1)").unwrap();
    let (tree, _field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");
    let Expression::NumberLiteral(num) = root else {
        panic!("Expected NumberLiteral, got {root:?}");
    };
    assert_eq!(num, "1");
}

/// Translates `expr` and returns the root's operator, its right operand, and the result type.
fn date_arith(expr: &str) -> (translate::BinaryOp, String, FieldType) {
    let cx = TestTranslator;
    let parse_tree = parser::parse(expr).unwrap();
    let (tree, field_type) = cx.translate(&parse_tree).unwrap();
    let root = tree.get_root().expect("a root node");
    let Expression::BinaryOperator(_, op, r, _) = root else {
        panic!("Expected BinaryOperator, got {root:?}")
    };
    let r = format!("{:?}", tree.get_expr_unchecked(*r));
    (*op, r, field_type)
}

#[test]
fn date_minus_date_is_days() {
    let (op, r, ty) = date_arith("SHIP_DATE - SHIP_DATE");
    assert_eq!(op, translate::BinaryOp::Sub);
    assert!(!r.starts_with("Cast"), "{r}");
    assert_eq!(ty, FieldType::Numeric { len: 99, dec: 0 });
}

#[test]
fn date_plus_minus_integer_is_uncast_date() {
    for expr in ["SHIP_DATE + 5", "SHIP_DATE - 5", "SHIP_DATE - A"] {
        let (_, r, ty) = date_arith(expr);
        assert!(!r.starts_with("Cast"), "{expr}: {r}");
        assert_eq!(ty, FieldType::Date, "{expr}");
    }
}

#[test]
fn date_plus_minus_numeric_is_cast_to_integer() {
    // Postgres has no date - numeric operator.
    for (expr, op) in [
        ("SHIP_DATE - VAL(ID)", translate::BinaryOp::Sub),
        ("SHIP_DATE + VAL(ID) * 7", translate::BinaryOp::Add),
        ("SHIP_DATE - 1.5", translate::BinaryOp::Sub),
    ] {
        let (got_op, r, ty) = date_arith(expr);
        assert_eq!(got_op, op, "{expr}");
        assert!(
            r.starts_with("Cast") && r.ends_with("\"integer\")"),
            "{expr}: {r}"
        );
        assert_eq!(ty, FieldType::Date, "{expr}");
    }
}

fn postgres_sql(expr: &str) -> String {
    let cx = TestTranslator;
    let parse_tree = parser::parse(expr).unwrap();
    let (tree, _) = cx.translate(&parse_tree).unwrap();
    format!("{}", Printer::new(tree, PrinterConfig::default()))
}

/// dBASE's TRIM removes trailing blanks only, as RTRIM does: a right-justified
///  key such as '    1305' keeps its leading blanks. ALLTRIM removes both.
#[test]
fn trim_is_trailing_only() {
    const ID: &str = r#"RPAD(COALESCE("ID", ''), 10, ' ')"#;
    assert_eq!(postgres_sql("TRIM(ID)"), format!("RTRIM({ID})"));
    assert_eq!(postgres_sql("RTRIM(ID)"), format!("RTRIM({ID})"));
    assert_eq!(postgres_sql("LTRIM(ID)"), format!("LTRIM({ID})"));
    assert_eq!(postgres_sql("ALLTRIM(ID)"), format!("TRIM({ID})"));
    assert_eq!(
        postgres_sql("TRIM('    1305    ')"),
        "RTRIM('    1305    ')"
    );
}

/// Comparing a trim with a trimmed blank (`Trim(x)=Trim(" ")`, the EXTERNALID tags'
///  `alltrim(externalid) <> alltrim(' ')`), in either order, tests whether the
///  trimmed value is empty, as in CodeBase. ALLTRIM and LTRIM used to compare
///  with SUBSTR(TRIM(' '),1,n) and were false for every row.
#[test]
fn trim_blank_comparison() {
    const ID: &str = r#"RPAD(COALESCE("ID", ''), 10, ' ')"#;
    for (expr, sql) in [
        (r#"Trim(ID)=Trim( " " )"#, format!("(RTRIM({ID})='')")),
        (r#"Trim(ID)<>Trim( " " )"#, format!("(RTRIM({ID})!='')")),
        ("alltrim(ID) <> alltrim(' ')", format!("(TRIM({ID})!='')")),
        ("ALLTRIM(ID) = ALLTRIM(' ')", format!("(TRIM({ID})='')")),
        ("LTRIM(ID) <> LTRIM(' ')", format!("(LTRIM({ID})!='')")),
        ("TRIM(' ') = TRIM(ID)", format!("(RTRIM({ID})='')")),
        ("ALLTRIM('   ') <> ALLTRIM(ID)", format!("(TRIM({ID})!='')")),
        ("TRIM(ID) = LTRIM(' ')", format!("(RTRIM({ID})='')")),
    ] {
        assert_eq!(postgres_sql(expr), sql, "{expr}");
    }
}

/// Only a trim compared with a trimmed literal of blanks is a blank test
#[test]
fn trim_comparison_not_blank_test() {
    const ID: &str = r#"RPAD(COALESCE("ID", ''), 10, ' ')"#;
    // a trimmed non-blank literal
    assert_eq!(
        postgres_sql("TRIM(ID) = TRIM('A ')"),
        format!("(RTRIM({ID})=RTRIM('A '))")
    );
    // an untrimmed blank literal
    assert!(!postgres_sql("ALLTRIM(ID) = ' '").contains("=''"));
}

/// A field compared with a trimmed blank compares its first character with a NUL
#[test]
fn field_vs_trimmed_blank() {
    assert_eq!(postgres_sql("ID = TRIM(' ')"), "FALSE");
    assert_eq!(postgres_sql("ALLTRIM('  ') <> ID"), "TRUE");
    // any text with no trim in it
    assert_eq!(postgres_sql("UPPER(ID) = TRIM(' ')"), "FALSE");
    assert_eq!(postgres_sql("ID + L_NAME <> LTRIM(' ')"), "TRUE");
    assert_eq!(postgres_sql("' ' = TRIM(' ')"), "FALSE");
    // a trim inside can start with its NULs, and empty text compares nothing
    for expr in [
        "UPPER(TRIM(ID)) = TRIM(' ')",
        "'' = TRIM(' ')",
        "A = TRIM(' ')",
    ] {
        assert!(
            !["FALSE", "TRUE"].contains(&postgres_sql(expr).as_str()),
            "{expr}"
        );
    }
    // an unknown field is still an error
    let cx = crate::translate::postgres::Translator {
        field_lookup: |_: Option<&str>, _: &str| Err("no such field".to_string()),
    };
    let parse_tree = parser::parse("NOSUCH = TRIM(' ')").unwrap();
    assert!(cx.translate(&parse_tree).is_err());
}
