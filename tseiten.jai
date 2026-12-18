Formula :: struct {
    clauses: [] Clause;
}

Clause :: struct {
    literals: [] Literal;
}

Literal :: struct {
    id: string;
    not: bool;
}

tseiten :: (op: *Operator) -> Formula, Table(string, void) {
    inner :: (op: *Operator, clauses: *[..] Clause, polarity: Polarity, counter: *int, added_variables: *Table(string, void)) -> string {
        if op.kind == .VARIABLE {
            return op.(*Variable).id;
        }

        id := sprint("x%", counter.*);
        counter.* += 1;

        table_add(added_variables, id, .{});

        if #complete op.kind == {
        case .AND;
            main_clause: [..] Literal;
            array_add(*main_clause, .{id, false});
            for arg: op.(*And).args {
                arg_id := inner(arg, clauses, polarity, counter, added_variables);

                if is_positive(polarity) {
                    array_add(clauses, .{array_copy(Literal.[.{arg_id, false}, .{id, true}])});
                }
                array_add(*main_clause, .{arg_id, true});
            }

            if is_negative(polarity) {
                array_add(clauses, .{main_clause});
            }
        case .IFF;
            arg1_id := inner(op.(*Implies).arg1, clauses, .BOTH, counter, added_variables);
            arg2_id := inner(op.(*Implies).arg2, clauses, .BOTH, counter, added_variables);

            if is_positive(polarity) {
                array_add(clauses, .{array_copy(Literal.[.{id, true}, .{arg1_id, true}, .{arg2_id, false}])});
                array_add(clauses, .{array_copy(Literal.[.{id, true}, .{arg1_id, false}, .{arg2_id, true}])});
            }
            if is_negative(polarity) {
                array_add(clauses, .{array_copy(Literal.[.{id, false}, .{arg1_id, false}, .{arg2_id, false}])});
                array_add(clauses, .{array_copy(Literal.[.{id, false}, .{arg1_id, true}, .{arg2_id, true}])});
            }
        case .IMPLIES;
            arg1_id := inner(op.(*Implies).arg1, clauses, invert(polarity), counter, added_variables);
            arg2_id := inner(op.(*Implies).arg2, clauses, polarity, counter, added_variables);

            if is_positive(polarity) {
                array_add(clauses, .{array_copy(Literal.[.{id, true}, .{arg1_id, true}, .{arg2_id, false}])});
            }
            if is_negative(polarity) {
                array_add(clauses, .{array_copy(Literal.[.{id, false}, .{arg1_id, false}])});
                array_add(clauses, .{array_copy(Literal.[.{id, false}, .{arg2_id, true}])});
            }
        case .NOT;
            arg_id := inner(op.(*Not).arg, clauses, invert(polarity), counter, added_variables);

            if is_positive(polarity) {
                array_add(clauses, .{array_copy(Literal.[.{id, true}, .{arg_id, true}])});
            }
            if is_negative(polarity) {
                array_add(clauses, .{array_copy(Literal.[.{id, false}, .{arg_id, false}])});
            }
        case .OR;
            main_clause: [..] Literal;
            array_add(*main_clause, .{id, true});
            for arg: op.(*Or).args {
                arg_id := inner(arg, clauses, polarity, counter, added_variables);

                if is_negative(polarity) {
                    array_add(clauses, .{array_copy(Literal.[.{arg_id, true}, .{id, false}])});
                }
                array_add(*main_clause, .{arg_id, false});
            }

            if is_positive(polarity) {
                array_add(clauses, .{main_clause});
            }
        case .VARIABLE;
            assert(false, "This should have been handled before");
        }

        return id;
    }

    Polarity :: enum {
        POSITIVE;
        NEGATIVE;
        BOTH;
    }

    invert :: (polarity: Polarity) -> Polarity {
        if polarity == {
        case .POSITIVE;
            return .NEGATIVE;
        case .NEGATIVE;
            return .POSITIVE;
        case .BOTH;
            return .BOTH;
        }
    }

    is_positive :: (polarity: Polarity) -> bool {
        return polarity == .POSITIVE || polarity == .BOTH;
    }

    is_negative :: (polarity: Polarity) -> bool {
        return polarity == .NEGATIVE || polarity == .BOTH;
    }

    clauses: [..] Clause;
    counter: int;
    added_variables: Table(string, void);
    id := inner(op, *clauses, .BOTH, *counter, *added_variables);
    array_add(*clauses, .{array_copy(Literal.[.{id, false}])});
    return .{ clauses }, added_variables;
}

print_cnf :: (cnf: Formula) -> string {
    b: String_Builder;
    for clause, i: cnf.clauses {
        if i > 0 {
            append(*b, " ∧ ");
        }

        append(*b, "(");

        for literal, i: clause.literals {
            if i > 0 {
                append(*b, " ∨ ");
            }

            if literal.not {
                append(*b, "¬");
            }
            append(*b, literal.id);
        }

        append(*b, ")");
    }
    return builder_to_string(*b);
}

#import "Hash_Table";
