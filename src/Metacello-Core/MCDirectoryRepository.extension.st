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
	"Pharo versions before 14 have the wrong Tonel version: the bootstrap loads Metacello in Pharo 10"
	directory := SystemVersion current major < 14 ifTrue: [
		"Remove the tonel://"
		aRepositorySpec description
			allButFirst: aRepositorySpec type size + 3
	] ifFalse: [
		aRepositorySpec description
	].

	^ self new
		  directory: directory asFileReference;
		  yourself
]

{ #category : '*Metacello-Core' }
MCDirectoryRepository class >> isAvailableFor: type [
	^ type = 'directory'
]
