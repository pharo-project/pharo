"
I am the root of the records of ancestry of Monticello: I know my direct `ancestors` and my `stepChildren`, and I answer questions over the ancestry graph (`hasAncestor:`, `commonAncestorWith:`, `commonAncestorsWith:`). Ancestors are version infos, so the graph is followed by asking each of them in turn.

My subclasses say whose ancestry it is:
- `MCWorkingAncestry`: the ancestry of a working copy (a package loaded in the image), which grows as versions are loaded or merged into it;
- `MCVersionInfo`: the ancestry of a saved version, with what identifies it (`id`, `name`, `message`, `date`, `time`);
- `MCLazyVersionInfo`: a version info that lets its ancestry be garbage collected and reloads it from the repositories on demand;
- `IceMCVersionInfo` (Iceberg): a lazy version info that reloads its ancestry from a git commit.

## Examples

```
MCAncestry instanceWorkingAncestryWithOneAncestor
```

## Design Rationale

- I only hold links (`ancestors`, `stepChildren`), and the graph algorithms live with them, so that every kind of node (working copy, saved version, lazy or Iceberg version) answers the same ancestry questions.
- Step children record versions linked to me outside of the ancestor line: they are kept apart from `ancestors` so that history traversal stays a plain ancestor walk, while `MCVersionSorter` still uses them (as step parents) to order versions.
- `hasAncestor:alreadySeen:` guards against visiting a node twice, because the ancestry is a graph with shared ancestors, not a tree. `commonAncestorsWith:` delegates the ordering to `MCVersionSorter` and answers the shared ancestors in that order.

## Usage

Who creates ancestries and who uses them:
1. A working copy owns a `MCWorkingAncestry`: `MCWorkingCopy>>#initialize` creates an empty one, `MCWorkingCopy>>#loaded:` replaces it with one whose ancestor is the loaded version, and `MCWorkingAncestry>>#addAncestor:` adds merged versions (as lazy infos, see `MCVersionInfo>>#lazy`).
2. Saving a version turns the working ancestry into a `MCVersionInfo`: `MCWorkingAncestry>>#infoWithName:message:`, called from `MCWorkingCopy>>#newVersionWithName:message:in:`. Readers of saved packages also create version infos (`TonelReader>>#loadVersionInfo`, `MCFileTreeReader>>#loadVersionInfo`, `MCWorkingCopy class>>#infoFromDictionary:cache:`), and Iceberg creates `IceMCVersionInfo` for packages saved in git commits (`IceSavedPackageVersion>>#info`).
3. A `MCVersion` keeps its version info (`info`). Merging and dependency checking query the graph: `MCMergeRecord` (`ancestorInfo`, `isAncestorMerge`), `MCVersionDependency>>#isFulfilledByAncestorsOf:`, and Iceberg when computing merges and cherry-picks (`IceMemoryCommit>>#commonMCAncestorWith:`).

A version info does not change once created. A working ancestry is mutable and lives as long as its working copy.

## Invariants and Assumptions

- `ancestors` and `stepChildren` never answer nil: they default to an empty array.
- Version infos are equal when they have the same `id`, so the same version read twice is recognized as one node of the graph.
"
Class {
	#name : 'MCAncestry',
	#superclass : 'Object',
	#instVars : [
		'ancestors',
		'stepChildren'
	],
	#category : 'Monticello-Versioning',
	#package : 'Monticello',
	#tag : 'Versioning'
}

{ #category : 'instances' }
MCAncestry class >> instanceWorkingAncestryWithOneAncestor [
	"The ancestry of a working copy loaded from a single version, which has no ancestor itself."

	<sampleInstance>
	| firstVersion |
	firstVersion := MCVersionInfo
		                name: 'MyPackage-me.1'
		                id: UUID new
		                message: 'First version'
		                date: Date today
		                time: Time now
		                ancestors: #(  ).
	^ MCWorkingAncestry new
		  addAncestor: firstVersion;
		  yourself
]

{ #category : 'ancestry' }
MCAncestry >> ancestors [
	^ ancestors ifNil: [#()]
]

{ #category : 'ancestry' }
MCAncestry >> commonAncestorWith: aNode [

	^ (self commonAncestorsWith: aNode) at: 1 ifAbsent: [ nil ]
]

{ #category : 'ancestry' }
MCAncestry >> commonAncestorsWith: aVersionInfo [

	| sharedAncestors mergedOrder sorter |
	sorter := MCVersionSorter new
						addVersionInfo: self;
						addVersionInfo: aVersionInfo.
	mergedOrder := sorter sortedVersionInfos.
	sharedAncestors := (sorter allAncestorsOf: self) intersection: (sorter allAncestorsOf: aVersionInfo).
	^ mergedOrder select: [:ea | sharedAncestors includes: ea]
]

{ #category : 'ancestry' }
MCAncestry >> hasAncestor: aVersionInfo [
	^ self
		hasAncestor: aVersionInfo
		alreadySeen: OrderedCollection new
]

{ #category : 'ancestry' }
MCAncestry >> hasAncestor: aVersionInfo alreadySeen: aList [
	(aList includes: self) ifTrue: [^ false].
	aList add: self.

	^ self = aVersionInfo or: [self ancestors anySatisfy: [:ea | ea hasAncestor: aVersionInfo alreadySeen: aList]]

]

{ #category : 'initialization' }
MCAncestry >> initialize [
	super initialize.
	ancestors := #().
	stepChildren := #()
]

{ #category : 'ancestry' }
MCAncestry >> stepChildren [
	^ stepChildren ifNil: [#()]
]
