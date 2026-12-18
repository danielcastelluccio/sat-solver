Operator :: struct {
    kind: Operator_Kind;
}

Operator_Kind :: enum {
    AND;
    IFF;
    IMPLIES;
    NOT;
    OR;
    VARIABLE;
}

And :: struct {
    using #as base: Operator;
    base.kind = AND;
    args: [] *Operator;
}

make_and :: (args: .. *Operator) -> *And {
    result := New(And);
    result.args = array_copy(args);
    return result;
}

Iff :: struct {
    using #as base: Operator;
    base.kind = IFF;
    arg1: *Operator;
    arg2: *Operator;
}

make_iff :: (arg1: *Operator, arg2: *Operator) -> *Iff {
    result := New(Iff);
    result.arg1 = arg1;
    result.arg2 = arg2;
    return result;
}

Implies :: struct {
    using #as base: Operator;
    base.kind = IMPLIES;
    arg1: *Operator;
    arg2: *Operator;
}

make_implies :: (arg1: *Operator, arg2: *Operator) -> *Implies {
    result := New(Implies);
    result.arg1 = arg1;
    result.arg2 = arg2;
    return result;
}

Not :: struct {
    using #as base: Operator;
    base.kind = NOT;
    arg: *Operator;
}

make_not :: (arg: *Operator) -> *Not {
    result := New(Not);
    result.arg = arg;
    return result;
}

Or :: struct {
    using #as base: Operator;
    base.kind = OR;
    args: [] *Operator;
}

make_or :: (args: .. *Operator) -> *Or {
    result := New(Or);
    result.args = array_copy(args);
    return result;
}

Variable :: struct {
    using #as base: Operator;
    base.kind = VARIABLE;
    id: string;
}

make_variable :: (id: string) -> *Variable {
    result := New(Variable);
    result.id = id;
    return result;
}

print_operator :: (b: *String_Builder, op: *Operator) {
    if op.kind == {
    case .AND;
        and := op.(*And);
        append(b, "(");
        print_operator(b, and.args[0]);
        for arg: array_view(and.args, 1) {
            append(b, " ∧ ");
            print_operator(b, arg);
        }
        append(b, ")");
    case .IFF;
        iff := op.(*Iff);
        append(b, "(");
        print_operator(b, iff.arg1);
        append(b, " ↔ ");
        print_operator(b, iff.arg2);
        append(b, ")");
    case .IMPLIES;
        implies := op.(*Implies);
        append(b, "(");
        print_operator(b, implies.arg1);
        append(b, " → ");
        print_operator(b, implies.arg2);
        append(b, ")");
    case .NOT;
        not := op.(*Not);
        append(b, "¬");
        print_operator(b, not.arg);
    case .OR;
        or := op.(*Or);
        append(b, "(");
        print_operator(b, or.args[0]);
        for arg: array_view(or.args, 1) {
            append(b, " ∨ ");
            print_operator(b, arg);
        }
        append(b, ")");
    case .VARIABLE;
        variable := op.(*Variable);
        append(b, variable.id);
    }
}

