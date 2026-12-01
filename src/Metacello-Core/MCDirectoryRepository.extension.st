Extension { #name : 'MCDirectoryRepository' }

{ #category : '*Metacello-Core' }
MCDirectoryRepository >> asRepositorySpec [

	^ (MetacelloRepositorySpec description: directory fullName)
		  type: 'directory';
		  yourself
]

{ #category : '*Metacello-Core' }
MCDirectoryRepository class >> createRepositoryFromSpec: aRepositorySpec [

	| directory |
	"Old Pharo versions have the wrong Tonel version"
	directory := SystemVersion current major <= 14 ifTrue: [
		aRepositorySpec description asFileReference
	] ifFalse: [
		"Remove the tonel://"
		aRepositorySpec description
			allButFirst: aRepositorySpec type size + 3
	].

	^ self new
		  directory: directory;
		  yourself
]

{ #category : '*Metacello-Core' }
MCDirectoryRepository class >> isAvailableFor: type [
	^ type = 'directory'
]
