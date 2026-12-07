# Fulminate regression tests

One `.c` file per fixed bug, each with a header comment saying what the test checks.  Run by
`tests/run-cn-exec.sh` only (the Fulminate workflow): they are not proof tests, so they are
kept out of `tests/cn`.  Written with the help of an AI assistant.

| Test | Checks |
|---|---|
| `alignas_member.c` | the CN version of a struct does not copy a member's alignment specifier |
| `compound_literal_access.c` | accesses into a compound literal are not instrumented; a named object indexed or assigned with one still is |
| `const_members.c` | a struct with members that cannot be assigned (a `const` array, a `const` struct, an array of structs with a `const` member) |
| `const_volatile_access.c` | accesses through pointers to `const` and `volatile` objects |
| `for_loop_declarations.c` | variables declared in a `for` loop's header are registered and released, however the loop is left |
| `ghost_arg_datatype.c` | a ghost argument of a datatype |
| `ghost_call_initialiser.c` | a call with ghost arguments as the whole initialiser of a declaration |
| `ghost_call_shapes.c` | calls with ghost arguments wherever a call can appear, for several return types and through a function pointer |
| `ghost_call_control_flow.c` | calls with ghost arguments after and inside loops, under `case`, `default` and user labels, and in loop headers |
| `ghost_call_unspecified_callee.c` | calls to functions without a specification around calls with ghost arguments |
| `ghost_args_unspecified_function.error.c` | ghost arguments passed to a function without a specification |
| `ghost_args_function_pointer.error.c` | the same through a function pointer |
| `ghost_args_two_mistakes.error.c`, `ghost_args_through_unspecified.error.c` | a missing ghost argument is reported even when another call's frame is on the stack |
| `global_in_cn_function.c` | a global named only in the body of a CN function |
| `loop_statements.c`, `loop_statements_after_loop.error.c` | CN statements in a loop body, under a case label and after a loop are checked where they are written |
| `owned_types_one_function_each.c` | one ownership function per C type |
| `stmt_expr_locals.c` | a GNU statement expression's locals are released after its last statement |
