"
I am a SmalltalkHub repository of the server a test started. I keep nothing in the package cache, which is a folder
"
Class {
	#name : 'MCSmalltalkhubTestRepository',
	#superclass : 'MCSmalltalkhubRepository',
	#instVars : [
		'baseURL'
	],
	#category : 'Monticello-Tests-Repository',
	#package : 'Monticello-Tests',
	#tag : 'Repository'
}

{ #category : 'testing' }
MCSmalltalkhubTestRepository class >> isEnabled [
	"Only for tests: the user does not create me"

	^ false
]

{ #category : 'testing' }
MCSmalltalkhubTestRepository class >> isResponsibleFor: aUrl [
	"My superclass is responsible for the addresses of smalltalkhub.com"

	^ false
]

{ #category : 'instance creation' }
MCSmalltalkhubTestRepository class >> server: aUrl [

	^ (self owner: 'Pharo' project: 'Pharo10')
		  baseURL: aUrl asString , 'mc/';
		  yourself
]

{ #category : 'accessing' }
MCSmalltalkhubTestRepository >> baseURL [

	^ baseURL
]

{ #category : 'accessing' }
MCSmalltalkhubTestRepository >> baseURL: aString [

	baseURL := aString
]

{ #category : 'private' }
MCSmalltalkhubTestRepository >> cacheRawVersionNamed: aString stream: contents [
	"Write nothing"
]
