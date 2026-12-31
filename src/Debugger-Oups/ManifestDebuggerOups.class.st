"
I decide what happens when something asks for a debugger, such as an unhandled error: open one, choose which, or log the error when no user can answer.

## Entry points

`OupsDebugRequest` is filled with an exception or a context, then receives `submit`.

```smalltalk
(OupsDebugRequest newForContext: thisContext) submit
```

`OupsDebuggerSystem` handles the request. It looks for the users of `TDebugger`, sorts them by rank and asks its selection strategy to open one of them. When a debugger fails to open, the error is still reported.

## Interactions with other packages

*Depends on*: `Debugger-Model`, for `DebugSession` and `TDebugger`.

*Used by*: `NewTools-Debugger`, `Morphic-Widgets`, `Calypso-SystemPlugins-Critic-Browser` and the other tools that open a debugger.

I name no debugger: I find them with `TDebugger`, so an image can load another one or none.

## Extension points

`OupsDebuggerSelectionStrategy` is subclassed to choose the debugger in another way.
"
Class {
	#name : 'ManifestDebuggerOups',
	#superclass : 'PackageManifest',
	#category : 'Debugger-Oups-Manifest',
	#package : 'Debugger-Oups',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDebuggerOups class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#Traits #'Kernel-CodeModel' #'Transcript-NonInteractive' #'System-Support')
]
