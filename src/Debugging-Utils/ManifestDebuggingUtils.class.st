"
I hold what a developer writes in the code to stop it: `Halt`, the messages `halt`, `haltIf:` and `haltOnce` of `Object`, and `Break`, the exception of the breakpoints installed by tools.
I also hold `LocalRecursionStopper`, which runs a block only once in a recursion.

*Used by*: `Debugger-Model`, `DebugPoints` and `General-Rules`, which finds the halts left in the code.

I am the first package of the debugging family: I load without the debugger. `BaselineOfSUnit` loads me alone, with the group `Utils` of `BaselineOfDebugging`.
"
Class {
	#name : 'ManifestDebuggingUtils',
	#superclass : 'PackageManifest',
	#category : 'Debugging-Utils-Manifest',
	#package : 'Debugging-Utils',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDebuggingUtils class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Kernel-CodeModel')
]
