"
I link the bytecode of a method to its source code, for the debugger: which node of the source runs at a program counter, and which variables can be read there.

## Entry points

- `debugInfo`, sent to a compiled method or block, answers the information. `Context` uses it to read a temporary by its name, with `tempNamed:`.
- `OnlineSourceDebugInfo` computes it with the compiler. `OfflineSourceDebugInfo` keeps a computed copy that works in an image without compiler.
- `symbolicBytecodes` answers the bytecodes as objects that a tool can show.

## Interactions with other packages

*Depends on*: `OpalCompiler-Core` for the scopes and the positions in the source, and `System-Interpreter` to decode the bytecode.

*Used by*: `Debugger-Model` and `Debugging-Core`, through the messages I add to `CompiledCode` and `Context`.
"
Class {
	#name : 'ManifestDebugInfo',
	#superclass : 'PackageManifest',
	#category : 'DebugInfo-Manifest',
	#package : 'DebugInfo',
	#tag : 'Manifest'
}
