Extension { #name : 'MCFileBasedRepository' }

{ #category : '*Metacello-Core' }
MCFileBasedRepository >> baselineOf: aProjectName [
	"The Monticello definitions of BaselineOf<aProjectName> as I hold it now: a directory names no version. nil when I hold none, as baselineOf:atVersion: answers"

	| info |
	info := (self versionInfoFromVersionNamed: 'BaselineOf' , aProjectName) ifNil: [ ^ nil ].
	^ (self versionWithInfo: info ifAbsent: [ ^ nil ]) snapshot definitions
]

{ #category : '*Metacello-Core' }
MCFileBasedRepository >> versionInfoFromVersionNamed: aString [
	"The info of my latest version whose name begins with aString. I ask for the file of that version: its name depends on my format (an .mcz file, a FileTree .package directory)"

	| versions |
	versions := self allVersionNames
		select: [ :each | each beginsWith: aString ].
	versions isEmpty ifTrue: [ ^ nil ].
	versions := versions asSortedCollection: [ :a :b |
		([ (a copyAfterLast: $.) asNumber ] on: Error do: [:ex | ex return: 0 ]) <= 
			([ (b copyAfterLast: $.) asNumber ] on: Error do: [:ex | ex return: 0 ]) ].
	^ self versionInfoFromFileNamed: (self allFileNamesForVersionNamed: versions last) first
]
