A partial compiler of Haskell, starting from GHC's Core language. This is a course project for CSCI-P523 Compilers.

Run `stack test` for the test cases. Of interest are the `Pi.hs` file which computes π, and the `Eval.hs` file which is an evaluator of untyped lambda calculus.

Run `stack run -- ⟨file⟩` to compile a file, dump the result to `tmp.c`, and report the results. You can compile the C file yourself by
```sh
gcc -include RTS/RTS.h RTS/RTS.c tmp.c
```

(This requires GHC 9.12.2 exactly to compile, but you can probably edit stack.yaml to not use system GHC.)

Since we have already implemented many passes in the homework and I don't seem to have enough time to duplicate the work, I'm doing this compromise: We compile to C and hand-off to gcc, but
- The code has bounded statement complexity, so the RCO pass is essentially done.
- All control flow is explicit using gcc's computed goto feature (except for calls into the runtime system) to jump between blocks.
- The code uses local variable, but needs no liveness analysis between blocks, i.e. all data flow between blocks are on the stack or using a fixed set of global variables (which stands for reserved registers).

This commit doesn't implement garbage collection yet.

# Structure
- `Core.Eval`: Interpreter of the GHC Core language. We directly use GHC's definition, and just drop any features we don't support.
- `STG`: The STG language
- `STG.Eval`: a naive interpreter (natural semantics) for STG.
- `STG.Machine`: The machine operational semantics for STG.
- `STG.Compile`: Compiler pass from Core to STG, which is essentially RCO.
- `C.Compile`: Compiler from STG to C.
- `C.Emit`: Passing the result off to gcc and plumbing.

# Notes

- Top-level bindings must be boxed in the STG machine, but GHC can emit top-level unboxed values of type `Addr#` for some godforsaken reason. It can be safely ignored unless we are using the `Typeable` class, I think.
- We only implemented the two kinds of lambda forms. One-shot and join point information is ignored and treated as ordinary non-updatable closures. However join points may have unboxed unit types, which we compile away.
- This implements the original push/enter model instead of the later eval/apply model (see https://www.microsoft.com/en-us/research/wp-content/uploads/2016/07/eval-apply-icfp.pdf). TLDR: eval/apply has a slight performance edge, and the push/enter model needs more complex optimizations to catch up. But for a basic compiler, push/enter is much more elegant.
- This returns a constructor by returning the closure node (so the arguments are closure arguments). The real implementation can also choose to make a "vectored return", depending on the number of arguments of the constructor.
- Our closures for partial application are implemented by an extra integer stored in the closure for the number of received arguments. The real implementation treats a partial application as an entirely new closure associated with new code. I don't know which one is better.
- Sometimes I will refer to notes named in square brackets, these are notes in the GHC source code.
