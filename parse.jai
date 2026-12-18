// Not doing a lot of error checking, maybe that should be improved
parse_lisp :: (s: string) -> *Operator {
    inner :: (s: *string) -> *Operator {
        consume_spaces(s);

        if s.*[0] == "(" {
            advance(s, 1);
            consume_spaces(s);
            function := consume_identifier(s);

            result: *Operator;
            if function == {
            case "and";
                args: [..] *Operator;
                while s.*[0] != ")" {
                    array_add(*args, inner(s));
                    consume_spaces(s);
                }
                result = make_and(..args);
            case "iff";
                arg1 := inner(s);
                arg2 := inner(s);
                result = make_iff(arg1, arg2);
            case "implies";
                arg1 := inner(s);
                arg2 := inner(s);
                result = make_implies(arg1, arg2);
            case "not";
                result = make_not(inner(s));
            case "or";
                args: [..] *Operator;
                while s.*[0] != ")" {
                    array_add(*args, inner(s));
                    consume_spaces(s);
                }
                result = make_or(..args);
            case;
                assert(false, "Unhandled function");
                return null;
            }

            consume_spaces(s);
            assert(s.*[0] == ")");
            advance(s, 1);
            return result;
        } else {
            id := consume_identifier(s);
            return make_variable(id);
        }
    }

    s := s;
    return inner(*s);
}

consume_identifier :: (s: *string) -> string {
    count := 0;
    while count < s.count && s.*[count] != " " && s.*[count] != ")" { // Probably should be stricter about what stops an identifier
        count += 1;
    }

    result := slice(s.*, 0, count);
    advance(s, count);
    return result;
}

consume_spaces :: (s: *string) {
    while s.*[0] == " " {
        advance(s, 1);
    }
}

#run {
    assert(eq_operator(
        parse_lisp("(iff (or (not a)) (implies b c))"),
        make_iff(make_or(make_not(make_variable("a"))), make_implies(make_variable("b"), make_variable("c")))));

    assert(eq_operator(
        parse_lisp("(and (or (not a) b c) (or a b c))"),
        make_and(make_or(make_not(make_variable("a")), make_variable("b"), make_variable("c")), make_or(make_variable("a"), make_variable("b"), make_variable("c")))));

    assert(eq_operator(
        parse_lisp("a"),
        make_variable("a")));
}

#import "String";
