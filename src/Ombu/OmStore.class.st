"
I am a repository of entries (`OmEntry`): I append entries, give them a reference (`OmReference`), and answer them back by reference or by enumeration. I am the root of the store hierarchy of Ombu, the persistence layer of Epicea, the change log of the system.

My subclasses decide where the entries live:
- `OmMemoryStore`: entries in a collection, gone with the image;
- `OmFileStore` and `OmBlockFileStore`: entries appended to a single file, read back lazily;
- `OmSessionStore`: wraps a file store and starts a new one when the image session changes;
- `OmNullStore`: a store that keeps nothing (Null Object).

The key messages are `newEntry:`, `entriesDo:`, `entryFor:ifPresent:ifAbsent:` and `headReference`.

## Examples

```
OmStore instanceInMemoryWithTwoEntries
```

## Design Rationale

- Clients (mainly `EpLog`) only see the protocol defined here, so the same log can work in memory, on a file, per session, or not at all, without knowing which.
- An entry knows its own reference: when I persist it in `newEntry:`, I put its `OmReference` in its tags under `selfReferenceKey` (`#self`), and `referenceTo:` reads it back. A reference is a global name (the store) plus a local name (the entry in the store), so entries of different stores can point to each other, e.g. Epicea events pointing to the event that triggered them.
- Entries are not kept as an array of objects: file stores read them lazily from disk, and `entries` and `entriesCount` are built from `entriesDo:`, which subclasses may override when they can do better.

## Usage

Who creates stores and who uses them:
1. `OmStoreFactory` (its `current` instance) creates and caches the file stores: `named:inDirectory:` answers the same store for the same file, `fromFile:` opens an existing one, `null` answers an `OmNullStore`. `EpLog class>>#newWithSessionStore` creates the `OmSessionStore` that `EpMonitor` records the changes of the image into, and `OmMemoryStore class>>#withAllEntries:` builds a store from existing entries.
2. An `EpLog` keeps its store and is its main user: `EpLog>>#addEntryWith:tags:` sends `newEntry:`, and the log browsers enumerate the entries back. Other clients use stores directly, e.g. `StPlaygroundPage>>#storeVersion` keeps the versions of a playground page and `EpLostChangesDetector` looks at the file below a log through `lowLevelFileStoreIfNone:`.
3. Stores are mutable: entries are only added, never removed. `refresh` rereads what changed on disk and `flush` writes what is buffered. A session store renews its file store by itself; the other ones live as long as their users keep them.

## Invariants and Assumptions

- An entry belongs to one store: adding it sets its `#self` tag, and `referenceTo:` fails for an entry that no store has persisted.
- `headReference` is the reference of the last entry added (`OmReference null` when there is none).
"
Class {
	#name : 'OmStore',
	#superclass : 'Object',
	#category : 'Ombu-Stores',
	#package : 'Ombu',
	#tag : 'Stores'
}

{ #category : 'instances' }
OmStore class >> instanceInMemoryWithTwoEntries [
	"An in-memory store holding two entries whose contents are strings."

	<sampleInstance>
	^ OmMemoryStore withAllContents: #( 'first entry' 'second entry' )
]

{ #category : 'accessing' }
OmStore class >> selfReferenceKey [

	^ #self
]

{ #category : 'accessing' }
OmStore >> directory [
	"Answer the directory where this store is located."

	^ self writingFileReference parent
]

{ #category : 'accessing' }
OmStore >> entries [
	"Answer all the entries the this store contains"

	| entries |
	entries := OrderedCollection new.

	self entriesDo: [ :entry | entries add: entry ].

	^ entries
]

{ #category : 'accessing' }
OmStore >> entriesCount [
	"Answer the number of entries that this store contains"

	^ self entries size
]

{ #category : 'enumerating' }
OmStore >> entriesDo: aBlockClosure [
	"Evaluate aBlockClosure with every entries this store contains"

	^ self subclassResponsibility
]

{ #category : 'accessing' }
OmStore >> entryFor: aReference [
	"Look for an entry"

	^ self
		entryFor: aReference
		ifPresent: [ :anEntry | ^ anEntry ]
		ifAbsent: [ NotFound signalFor: aReference ]
]

{ #category : 'accessing' }
OmStore >> entryFor: aReference ifPresent: presentBlockClosure ifAbsent: absentBlockClosure [
	"Look for an entry, evaluating either the first block closure if present or the second if absent."

	^ self subclassResponsibility
]

{ #category : 'accessing' }
OmStore >> entryReferences [
	"Answer OmReference instances for all the entries in this store"

	^ self entries collect: [:each | self referenceTo: each ]
]

{ #category : 'accessing' }
OmStore >> firstEntryIfAbsent: absentBlock [
	"Answer the first entry of this store, or execute absentBlock"

	self entriesDo: [ :entry | ^ entry ].

	^ absentBlock value
]

{ #category : 'refreshing' }
OmStore >> flush [
	"Flush any buffered state"
]

{ #category : 'accessing' }
OmStore >> headReference [
	"Answer a reference to the last entry added to this store."

	^ self subclassResponsibility
]

{ #category : 'accessing' }
OmStore >> lowLevelFileStoreIfNone: aBlock [
	"Needed by EpLostChangesDetector"

	^ self subclassResponsibility
]

{ #category : 'writing' }
OmStore >> newEntry: anEntry [
	"Persist a new entry"

	self subclassResponsibility
]

{ #category : 'accessing' }
OmStore >> referenceTo: anEntry [
	"Answer a reference to an entry."

	^ anEntry tags
		at: self selfReferenceKey
		ifAbsent: [ self error: 'Invalid entry: ', anEntry asString ]
]

{ #category : 'accessing' }
OmStore >> referenceToLocalName: aString [

	^ OmReference globalName: self globalName localName: aString
]

{ #category : 'refreshing' }
OmStore >> refresh [

	^ self subclassResponsibility
]

{ #category : 'accessing' }
OmStore >> selfReferenceKey [

	^ self class selfReferenceKey
]

{ #category : 'accessing' }
OmStore >> writingFileReference [
	"Answer the file reference where the method #newEntry: would persist a new entry."

	self subclassResponsibility
]
