"
I am a repository for tests that only knows the names of its versions, as the tags of a git repository.
"
Class {
	#name : 'MetacelloVersionsTestRepository',
	#superclass : 'MCRepository',
	#instVars : [
		'versions'
	],
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'instance creation' }
MetacelloVersionsTestRepository class >> names: someNames [

	^ self new
		  names: someNames;
		  yourself
]

{ #category : 'accessing' }
MetacelloVersionsTestRepository >> description [

	^ 'versions test repository'
]

{ #category : 'initialization' }
MetacelloVersionsTestRepository >> names: someNames [

	versions := someNames collect: [ :each | MetacelloProjectVersion name: each ]
]

{ #category : 'accessing' }
MetacelloVersionsTestRepository >> versions [

	^ versions
]
