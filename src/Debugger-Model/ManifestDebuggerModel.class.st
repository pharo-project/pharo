"
I hold the model of the debuggers: an interrupted process, and the operations on it, such as step into, step over, restart a method or replace its code.
I have no user interface, and I do not choose which debugger opens: that is the job of `Debugger-Oups`.

## Entry points

`DebugSession` holds the interrupted process and context, and does the operations.

## Interactions with other packages

*Depends on*: `Debugging-Core`, which adds to the processes and contexts the messages that execute them step by step, and `Debugging-Utils`, for the breakpoints.

*Used by*: `Debugger-Oups`, `Debugger-CLI`, `NewTools-Debugger` and `Sindarin`.

*Must not depend on*: any user interface. The class comment of `DebugSession` says that what is selected in the debugger is not my concern.

## Extension points

A class that uses the trait `TDebugger` is a debugger: `Debugger-Oups` finds it and can open it. `StDebugger`, the debugger of Pharo, does so.
"
Class {
	#name : 'ManifestDebuggerModel',
	#superclass : 'PackageManifest',
	#category : 'Debugger-Model-Manifest',
	#package : 'Debugger-Model',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDebuggerModel class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #( #'Tool-Base' #DebugInfo #'OpalCompiler-Core' )
]
