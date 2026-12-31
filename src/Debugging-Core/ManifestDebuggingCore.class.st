"
I add to the processes and contexts the messages that execute them step by step in the image, such as `Process>>#step:`, `Context>>#stepToSendOrReturn` and `Context class>>#runSimulated:`.
I am almost only extensions of `Context`, `Process`, `InstructionStream` and `Exception`.

*Used by*: `Debugger-Model`, which builds the operations of a debugger with me. I also give `Exception>>#retry` and `Exception>>#retryUsing:`, which any program can send.
"
Class {
	#name : 'ManifestDebuggingCore',
	#superclass : 'PackageManifest',
	#category : 'Debugging-Core-Manifest',
	#package : 'Debugging-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDebuggingCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Streams' #'Collections-Abstract' #'OpalCompiler-Core' #'System-NumberPrinting' #'AST-Core' #DebugInfo #'Kernel-BytecodeEncoders')
]
