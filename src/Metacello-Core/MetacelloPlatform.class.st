"
I am some kind of Utility to centralize some behavior such as the display of progress bar but also a hook to let some other projects such as Iceberg extend Metacello behaviors.
"
Class {
	#name : 'MetacelloPlatform',
	#superclass : 'Object',
	#classVars : [
		'Current'
	],
	#category : 'Metacello-Core-Model',
	#package : 'Metacello-Core',
	#tag : 'Model'
}

{ #category : 'accessing' }
MetacelloPlatform class >> current [
	Current
		ifNil: [Current := MetacelloPlatform new].
	^ Current
]

{ #category : 'accessing' }
MetacelloPlatform class >> current: aPlatform [
	"Make aPlatform the current one, for example a plain MetacelloPlatform in tests (Iceberg's platform clones repositories); nil goes back to the default"

	Current := aPlatform
]

{ #category : 'class initialization' }
MetacelloPlatform class >> initialize [

	self select
]

{ #category : 'class initialization' }
MetacelloPlatform class >> select [
  Current := self new
]

{ #category : 'class initialization' }
MetacelloPlatform class >> unselect [
  MetacelloPlatform current class = self
    ifTrue: [ Current := nil ]
]

{ #category : 'repository creation' }
MetacelloPlatform >> createPharoSourceRepository [
	"The repository of the Pharo source (see MetacelloPharoSource). On GitHub it is always downloaded as a zip, cached per commit: a platform that clones github:// repositories, such as Iceberg's, would clone the whole Pharo repository instead"

	| spec |
	spec := MetacelloRepositorySpec description: MetacelloPharoSource value.
	spec type = 'github' ifTrue: [ ^ MCGitHubRepository location: spec description ].
	^ self createRepository: spec
]

{ #category : 'repository creation' }
MetacelloPlatform >> createRepository: aRepositorySpec [

	aRepositorySpec type = 'pharo' ifTrue: [ ^ self createPharoSourceRepository ].
	^ MCRepository newRepositoryFromSpec: aRepositorySpec
]

{ #category : 'repository creation' }
MetacelloPlatform >> extractTypeFromDescription: description [

	description ifNil: [ ^ nil ].
	((description beginsWith: '/') or: [ description second = $: ]) ifTrue: [ ^ 'directory' ].
	(description beginsWith: 'dictionary://') ifTrue: [ ^ 'dictionary' ].
	(description beginsWith: 'filetree://') ifTrue: [ ^ 'filetree' ].
	(description beginsWith: 'tonel://') ifTrue: [ ^ 'tonel' ].
	(description beginsWith: 'github://') ifTrue: [ ^ 'github' ].
	(description beginsWith: 'bitbucket://') ifTrue: [ ^ 'bitbucket' ].
	(description beginsWith: 'ftp://') ifTrue: [ ^ 'ftp' ].
	description = MetacelloPharoSource repositoryDescription ifTrue: [ ^ 'pharo' ].
	^ 'http'
]

{ #category : 'execution' }
MetacelloPlatform >> withMetacelloLoadSessionDo: aBlock [ 

	aBlock value
]
