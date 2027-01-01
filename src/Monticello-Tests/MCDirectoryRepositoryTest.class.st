Class {
	#name : 'MCDirectoryRepositoryTest',
	#superclass : 'MCRepositoryTest',
	#instVars : [
		'directory'
	],
	#category : 'Monticello-Tests-Repository',
	#package : 'Monticello-Tests',
	#tag : 'Repository'
}

{ #category : 'actions' }
MCDirectoryRepositoryTest >> addVersion: aVersion [
	
	(directory / aVersion fileName) asFileReference
		binaryWriteStreamDo: [ :stream |
			aVersion fileOutOn: stream ]
]

{ #category : 'accessing' }
MCDirectoryRepositoryTest >> directory [
	directory ifNil:
		[directory := 'mctest' asFileReference.
		directory ensureCreateDirectory].
	^ directory
]

{ #category : 'running' }
MCDirectoryRepositoryTest >> setUp [
	super setUp.
	repository := MCDirectoryRepository new directory: self directory
]

{ #category : 'running' }
MCDirectoryRepositoryTest >> tearDown [

	self directory ensureDeleteAll.
	super tearDown
]

{ #category : 'tests' }
MCDirectoryRepositoryTest >> testSourcesAreInItsFolder [

	self assertCollection: repository sourceDirectories hasSameElements: { self directory }
]

{ #category : 'tests' }
MCDirectoryRepositoryTest >> testTheCacheHasNoSources [
	"The cache has a folder, but only with copies of packages of other repositories"

	self assertEmpty: (MCCacheRepository new directory: self directory) sourceDirectories
]
