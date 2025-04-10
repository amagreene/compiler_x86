# Implementation Notes

To garbage collect register-allocated values, we push them onto the stack (so that our gc
finds them when it walks the stack), then we pop them off the stack when gc is done.

We don't use colored registers when unpacking closures. For example, in
    let y = 3, foo = (lambda x: x + y) in foo(4)
Function arguments (x) are still accessed based on their offset from RBP.
Free variables (y) that are stored in closures are still accessed based on their offset from RBP.

In this design, the only things that use colored registers are let-bound variables.

We also decided to desugar bblanks into bnames so that we can keep track of register allocation 
info if there are assignments within the bblank assignment.

# Known Bugs

Our garbage collector sometimes breaks when trying to collect values that have gone out of scope.
We commented-out garbage collection in the submission, but to see the errors you can:
change line 2038 of compile.ml from 
    `let garbage_collection = [] in`
to 
    `let garbage_collection = reserve (Int64.of_int total_moving) t_tag in`
and change line 1679 of compile.ml from 
    `let garbage_collection = [] in`
to 
    `let garbage_collection = reserve heap_addition lambda_tag in`
and run the `suite_gc` set of tests in test.ml.

# Testing

We tested register allocation manually by comparing the assembly and printstack() outputs
of running tests with naive_stack_allocation and register_allocation.
