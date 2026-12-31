"
I hold the jobs: blocks that run while they tell their progress, so that a user interface can show it.

## Entry points

```smalltalk
[ :job |
	job title: 'Let us get started'.
	1 to: 10 do: [ :index |
		job progress: index / 10 title: 'Step ' , index printString.
		100 milliSeconds wait ] ] asJob run
```

- `Job` is the main class. `Job current` answers the job that runs in the active process.
- `JobStart`, `JobChange` and `JobEnd` are announced by `Job jobAnnouncer`.

## Interactions with other packages

*Used by*:
- `Morphic-Widgets`, which shows the progress bars, and `Spec2-Core`.
- `Epicea`, to know which job a change comes from.
- The code that takes time, such as `Monticello`, `Compression` and `MonticelloRemoteRepositories`.

*Must not depend on*: any user interface. I only announce: without interface, a job runs and shows nothing.
"
Class {
	#name : 'ManifestJobs',
	#superclass : 'PackageManifest',
	#category : 'Jobs-Manifest',
	#package : 'Jobs',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestJobs class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Benchmark')
]
