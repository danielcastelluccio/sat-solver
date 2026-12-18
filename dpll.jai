Binding :: struct {
    id: string;
    assignment: bool;
}

dpll :: (cnf: Formula) -> bool, [] Binding {
    inner :: (cnf: Formula, bindings: *[..] Binding) -> bool {
        sat, valid := is_sat(cnf);
        if valid {
            return sat;
        }

        id := select_variable(cnf);

        bindings_count := bindings.count;
        for assignment: bool.[false, true] {
            cnf_new := dpll_bind(cnf, bindings, id, assignment);
            cnf_new = unit_propogate(cnf_new, bindings);
            if inner(cnf_new, bindings) {
                return true;
            } else {
                bindings.count = bindings_count;
            }
        }

        return false;
    }

    bindings: [..] Binding;
    cnf := unit_propogate(cnf, *bindings);
    sat := inner(cnf, *bindings);
    return sat, bindings;
}

select_variable :: (cnf: Formula) -> string {
    for clause: cnf.clauses {
        if clause.literals.count > 0 {
            return clause.literals[0].id;
        }
    }

    assert(false, "No valid literal found to bind, select_variable probable should not be called in this case");
    return "";
}

dpll_bind :: (cnf: Formula, bindings: *[..] Binding, id: string, assignment: bool) -> Formula {
    array_add(bindings, .{id, assignment});

    // There probably is a better data structure to use, that will be better
    // than copying basically everything for every assignment
    new_clauses: [..] Clause;

    for clause: cnf.clauses {
        new_literals: [..] Literal;

        remove_clause := false;
        for literal: clause.literals {
            if literal.id == id {
                if assignment == literal.not {
                    continue;
                } else {
                    remove_clause = true;
                    break;
                }
            } else {
                array_add(*new_literals, literal);
            }
        }

        if !remove_clause {
            array_add(*new_clauses, .{new_literals});
        }
    }

    return .{new_clauses};
}

is_sat :: (cnf: Formula) -> sat: bool, valid: bool {
    if cnf.clauses.count == 0 {
        return true, true;
    }

    for clause: cnf.clauses {
        if clause.literals.count == 0 {
            return false, true;
        }
    }

    return false, false;
}

unit_propogate :: (cnf: Formula, bindings: *[..] Binding) -> Formula {
    for clause: cnf.clauses {
        if clause.literals.count == 1 {
            return unit_propogate(dpll_bind(cnf, bindings, clause.literals[0].id, !clause.literals[0].not), bindings);
        }
    }

    return cnf;
}
