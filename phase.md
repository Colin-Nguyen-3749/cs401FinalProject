# Manu: A basic md file for the big picture of this project. I even wrote down my understanding of each phase. 
# OKml Interpreter Phases

All the code should be in `interpreter/lib/` and any sort of testing like unit tests should be kept in `interpreter/test/`.
Side note: Run `dune build` and then `dune test` after each phase. Move on to the next phase only when every test passes. 
Just to be on the safe side and ensure we're all on the same page, I wrote down what each phase carries out at the end. 
I did constantly mention comparing results to Ocaml to ensure correctness. We can make changes around edge cases if/when needed. 

## Phase 0: Basic Setup
- Files: `lib/dune`, `bin/dune`, `test/dune`
- Set up the build so the lexer, parser and library compile together.
- Check that `dune build` runs without errors.

This phase ensures the project compiles so every later phase has a working base to build on.

## Phase 1: Reader
- File: `reader.ml`
- Implement reading a source file into a string.
- Carry out unit tests (`test_reader.ml`).

This phase ensures the interpreter can open a program file and read all of its code.

## Phase 2: Lexer and Parser
- Files: `lexer.mll`, `parser.mly`
- Implement turning OKml source code into an AST.
- Make sure the parser has no conflicts.
- Carry out unit tests (`test_parser.ml`).

This phase ensures every valid OKml program is understood correctly (with the right order of operations and that invalid code is rejected).

## Phase 3: Evaluator
- Files: `ast_util.ml` (shared helpers), `eval.ml`
- Implement running an AST step by step until it reaches a value.
- Carry out unit tests (`test_eval.ml`) and compare the results with real OCaml.

This phase ensures programs actually run and give the same answers OCaml would.

## Phase 4: Typechecker
- File: `typechecker.ml`
- Implement unification then type inference.
- Carry out unit tests (`test_typechecker.ml`).

This phase ensures programs with type errors are caught and rejected before they run.

## Phase 5: Optimizer
- File: `opt.ml`
- Implement constant propagation.
- Carry out unit tests (`test_opt.ml`) and check that the optimized programs give the same results as the originals.

This phase ensures programs are simplified ahead of time without changing what they do.

## Final Check
- Run the sample programs in `test/programs/` end to end:
  `dune exec ./bin/main.exe -- test/programs/fact.ml`
- Compare the results with real OCaml.
- Never edit `exp.ml`, `type.ml` or any `.mli` file.
- Submit the contents of `lib/` to Gradescope as flat files.

This check ensures all the phases work together from start to finish and the project is ready to submit.
