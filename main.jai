main :: () {
    op := make_iff(make_or(make_not(make_variable("a"))), make_implies(make_variable("b"), make_variable("c")));

    {
        b: String_Builder;
        print_operator(*b, op);
        print("%\n", builder_to_string(*b));
    }

    cnf, added_variables := tseiten(op);
    print("%\n", print_cnf(cnf));

    sat, bindings := dpll(cnf);

    if sat {
        print("SAT\n");
        for binding: bindings {
            if table_contains(*added_variables, binding.id) then continue;
            print("% = %\n", binding.id, binding.assignment);
        }
    } else {
        print("UNSAT\n");
    }

    // new_op := remove_implications(op);

    // {
    //     b: String_Builder;
    //     print_operator(*b, new_op);
    //     print("%\n", builder_to_string(*b));
    // }
}

// Not needed for Tseiten transformation
remove_implications :: (op: *Operator) -> *Operator {
    if #complete op.kind == {
    case .AND;
        and := op.(*And);

        args := NewArray(and.args.count, *Operator);
        for arg, i: and.args {
            args[i] = remove_implications(arg);
        }
        return make_and(..args);
    case .IFF;
        iff := op.(*Iff);
        return make_and(make_or(make_not(remove_implications(iff.arg1)), remove_implications(iff.arg2)), make_or(make_not(remove_implications(iff.arg2)), remove_implications(iff.arg1)));
    case .IMPLIES;
        implies := op.(*Implies);
        return make_or(make_not(remove_implications(implies.arg1)), remove_implications(implies.arg2));
    case .NOT;
        not := op.(*Not);
        return make_not(remove_implications(not.arg));
    case .OR;
        or := op.(*Or);

        args := NewArray(or.args.count, *Operator);
        for arg, i: or.args {
            args[i] = remove_implications(arg);
        }
        return make_or(..args);
    case .VARIABLE;
        return op;
    }
}

#load "dpll.jai";
#load "tseiten.jai";
#load "operators.jai";

#import "Basic";
