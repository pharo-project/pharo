"
I rebuild the syntax tree of a method from its bytecode, for the methods whose source code is missing.

## Entry points

- `decompile`, sent to a compiled method, answers its tree. It is a method of `OpalCompiler-Core`, which calls `FBDDecompiler` when I am loaded.
- `FBDOptimizedMessagesRewriter` puts back in the tree the messages that the compiler had inlined, such as `ifTrue:`.
- `FBIRBytecodeDecompiler` stops earlier: it answers the intermediate representation of the compiler (IR).

## Interactions with other packages

*Depends on*: `AST-Core` for the nodes, `System-Interpreter` to read the bytecode, and `OpalCompiler-Core` for the IR.

*Used by*: `OpalCompiler-Core`, only if I am present. `BaselineOfFuel` and `BaselineOfUnifiedFFI` load me too.
"
Class {
	#name : 'ManifestFlashbackDecompiler',
	#superclass : 'PackageManifest',
	#category : 'Flashback-Decompiler-Manifest',
	#package : 'Flashback-Decompiler',
	#tag : 'Manifest'
}
