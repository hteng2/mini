The build subcommand prints the lowered IR to stdout and writes the
bytecode to the requested path. Dump the bytes to check the vm.md
encoding for a program using constants, closures, tuples, destructuring,
lists, indexing and calls.

  $ minic build cases/bytecode.mini bytecode.mbc

  $ od -An -t u1 bytecode.mbc
    16   0   0   0   0   0   0   0   8   0   0   0   0   0   0   0
     0   0   2   0   0   0   0   0   0   0   5   0   0   0   0   0
     0   0  10   0   1   0   0   0   0   0   0   0  10   1   1   0
     0   0   0   0   0   0   0   0   1   0   0   0   0   0   0   0
     3   1  13   0  10   0  11   0   0   0   0   0   0   0   1   0
     2   0   0   0   1   0   0   0   0   0   0   0   0   0   2   0
     0   0   0   0   0   0   6   0   2   0   0   0   0   0   0   0
    10   0  12   0   0   0   0   0   0   0   1   0   2   0  10   1
    12   0   0   0   0   0   0   0   7   0  10   0  13   0   0   0
     0   0   0   0  10   0  14   0   0   0   0   0   0   0   1   0
     2   0  10   1  13   0   0   0   0   0   0   0  10   1  14   0
     0   0   0   0   0   0  10   1  11   0   0   0   0   0   0   0
    10   1  13   0   0   0   0   0   0   0   9   0   4   0   3   0
     0   0   0   0   0   0  10   0  15   0   0   0   0   0   0   0
     1   0   2   0  10   1  15   0   0   0   0   0   0   0   0   0
     2   0   0   0   0   0   0   0   5   0  13   0
