"
I am the version of a project in dev mode: higher than any other version, so nothing replaces me. I keep the description the dev root was created with (github://pharo-graphics/Bloc:master/src), as written: the project is read and loaded from its repository as described, and printed as that description.
"
Class {
	#name : 'MetacelloDevVersion',
	#superclass : 'Object',
	#instVars : [
		'description'
	],
	#category : 'Metacello-Core',
	#package : 'Metacello-Core'
}

{ #category : 'instance creation' }
MetacelloDevVersion class >> description: aDescriptionString [
	"The dev version of the root described by aDescriptionString, as written"

	^ self new setDescription: aDescriptionString
]

{ #category : 'accessing' }
MetacelloDevVersion >> < aVersion [
	"Nothing is higher than a project in dev mode"

	^ false
]

{ #category : 'comparing' }
MetacelloDevVersion >> = anObject [

	^ self class = anObject class and: [ description = anObject description ]
]

{ #category : 'accessing' }
MetacelloDevVersion >> baselineOf: aProjectName in: aRepository from: aSource [
	"The Monticello definitions of BaselineOf<aProjectName>, from the repository as my description names it: at the ref it writes"

	^ (aSource repositoryAt: description) baselineOf: aProjectName
]

{ #category : 'accessing' }
MetacelloDevVersion >> description [

	^ description
]

{ #category : 'accessing' }
MetacelloDevVersion >> descriptionIn: aRepository [
	"The description to read from: mine, as written"

	^ description
]

{ #category : 'accessing' }
MetacelloDevVersion >> descriptionOf: aCandidate [
	"The description to load aCandidate from: its dev root's, as written"

	^ self descriptionIn: aCandidate repository
]

{ #category : 'accessing' }
MetacelloDevVersion >> fileFormatIn: aRepository from: aSource [
	"The format of the packages of the repository as my description names it"

	^ (aSource repositoryAt: description) fileFormat
]

{ #category : 'accessing' }
MetacelloDevVersion >> hasMajor: anInteger [
	"A project in dev mode is at a ref, never at a major"

	^ false
]

{ #category : 'comparing' }
MetacelloDevVersion >> hash [

	^ description hash
]

{ #category : 'accessing' }
MetacelloDevVersion >> isSameMajorAs: aVersion [
	"A project in dev mode replaces every request of it, so the only version of its repository it meets is itself, selected again"

	^ self = aVersion
]

{ #category : 'accessing' }
MetacelloDevVersion >> printOn: aStream [

	aStream nextPutAll: description
]

{ #category : 'accessing' }
MetacelloDevVersion >> setDescription: aDescriptionString [

	description := aDescriptionString
]
