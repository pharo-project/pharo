"
I let a user attach an action to a piece of code without changing its source: stop there, record a value, count the passages, run a script.

## Entry points

- `DebugPointManager` installs the debug points, on a node of a method or on the accesses to a variable, for all the instances of a class or for one object.
- `BreakDebugPoint` stops the execution, and `WatchDebugPoint` records the values of a node.
- `DebugPoint class>>#all` answers the installed debug points.

## Interactions with other packages

*Depends on*:
- `Reflectivity`: a debug point is installed with a metalink.
- `Debugging-Utils`, for `Break`, the exception that a breakpoint signals.
- `System-Announcements`, to remove the debug points of the methods and classes that are modified or removed.

*Used by*: `Calypso-SystemPlugins-DebugPoints-Browser`, `NewTools-DebugPointsBrowser` and `NewTools-Debugger`. They follow my changes with the subclasses of `DebugPointAnnouncement`.

## Extension points

- `DebugPointCheckBehavior` is subclassed to decide whether a debug point is hit, such as `ConditionBehavior`.
- `DebugPointMetaBehavior` is subclassed to do something when it is hit, such as `TranscriptBehavior`.
- `DebugPoint` is subclassed for a new kind of debug point. Prefer a behavior when one is enough: it works with every debug point.
"
Class {
	#name : 'ManifestDebugPoints',
	#superclass : 'PackageManifest',
	#category : 'DebugPoints-Manifest',
	#package : 'DebugPoints',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDebugPoints class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'OpalCompiler-Core' #'Transcript-NonInteractive' #'Announcements-Core' #'Collections-Abstract' #MenuRegistration #'Debugging-Core')
]
