"
I run code in the background: tasks, the futures that give their result, pools of workers, and services that repeat a task.

## Entry points

```smalltalk
[ 2 + 2 ] future onSuccessDo: [ :result | self inform: result printString ]
```

- `aBlock schedule` runs a block without waiting for a result.
- `aBlock future` answers a `TKTFuture`, which runs its callbacks when the result, or the error, is known.
- A runner says where the tasks run: in a new process (`TKTNewProcessTaskRunner`), in the present one (`TKTLocalProcessTaskRunner`), in one process with a queue (`TKTWorker`), or in a pool of them (`TKTWorkerPool`).
- `TKTConfiguration` answers the profile in use, which says which runner and which error handler are used by default.

## Interactions with other packages

*Depends on*: `Collections-Atomic`, for the queues shared between the processes.

*Used by*: the tools that must not block the user interface, such as `NewTools-Spotter`, `NewTools-Finder` and `Iceberg-Plugin-GitHub`.

## Extension points

- `TKTService` is subclassed to run the same step again and again, such as a server or a watcher.
- `TKTProfile` is subclassed to change the defaults.
"
Class {
	#name : 'ManifestTaskIt',
	#superclass : 'PackageManifest',
	#category : 'TaskIt-Manifest',
	#package : 'TaskIt',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestTaskIt class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
