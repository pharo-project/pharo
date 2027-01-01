"
I know the bytecode: I encode it, and I read a compiled method one instruction after the other.

## Entry points

- `InstructionStream` interprets the bytecodes of a method and sends a message to its client for each of them.
- `BytecodeEncoder` maps the instructions to bytecodes. `EncoderForSistaV1` does it for the bytecode set of Pharo.

## Interactions with other packages

*Used by*: `OpalCompiler-Core` to generate the bytecode, and `Debugger-Model`, `DebugInfo` and `Flashback-Decompiler` to read it.

## Extension points

Subclass `InstructionClient` to do something with each instruction. The decompiler does it.
"
Class {
	#name : 'ManifestSystemInterpreter',
	#superclass : 'PackageManifest',
	#category : 'System-Interpreter-Manifest',
	#package : 'System-Interpreter',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemInterpreter class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Support')
]
