"
I hold queues that several processes can use at the same time without blocking each other. They rely on simple assignments that the virtual machine does not interrupt, instead of a lock.

- `WaitfreeQueue` is a first-in first-out queue. It fits best when many processes add and one takes. Reading an empty queue answers a default value.
- `AtomicSharedQueue` is the same queue, with `next` to wait for an item.
- `LIFOQueue` is a stack.

`SharedQueue`, in `Collections-Sequenceable`, is the queue protected by a monitor.

## Interactions with other packages

*Used by*: `TaskIt`, `Morphic-Core`, `OSWindow-Core` and `Calypso-Browser`, to pass work from one process to another.
"
Class {
	#name : 'ManifestCollectionsAtomic',
	#superclass : 'PackageManifest',
	#category : 'Collections-Atomic-Manifest',
	#package : 'Collections-Atomic',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsAtomic class >> dependencies [
	^ #(#Kernel)
]

{ #category : 'meta-data - dependency analyser' }
ManifestCollectionsAtomic class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams')
]

{ #category : 'meta data' }
ManifestCollectionsAtomic class >> packageName [
	^ #'Collections-Atomic'
]
