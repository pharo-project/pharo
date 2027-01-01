"
A repository read from zips, as those of GitHub, answers the baselines of any of its versions, read from the zip of that version. The zip is in the download cache already, unpacked: these tests never use the network
"
Class {
	#name : 'MetacelloZipBaselineTest',
	#superclass : 'TestCase',
	#instVars : [
		'cacheDirectory'
	],
	#category : 'Metacello-Tests',
	#package : 'Metacello-Tests'
}

{ #category : 'asserting' }
MetacelloZipBaselineTest >> assert: definitions defineClassNamed: aName [

	self assert: (definitions anySatisfy: [ :each | each description first asString = aName ])
]

{ #category : 'helpers' }
MetacelloZipBaselineTest >> repository [

	^ MetacelloZipTestRepository location: 'ziptest://owner/project:abc123/src'
]

{ #category : 'running' }
MetacelloZipBaselineTest >> setUp [
	super setUp.
	cacheDirectory := (FileReference newTempFilePrefix: 'MetacelloZipBaselineTest' suffix: '') ensureCreateDirectory.
	MetacelloZipTestRepository cacheDirectory: cacheDirectory.
	self unpackVersion: 'abc123' holding: 'Foo'.
	self unpackVersion: 'def456' holding: 'Bar'
]

{ #category : 'running' }
MetacelloZipBaselineTest >> tearDown [

	MetacelloZipTestRepository forgetCache.
	cacheDirectory ensureDeleteAll.
	super tearDown
]

{ #category : 'tests' }
MetacelloZipBaselineTest >> testAnswersNoBaselineItDoesNotHold [

	self assert: (self repository baselineOf: 'Bar') isNil
]

{ #category : 'tests' }
MetacelloZipBaselineTest >> testReadsTheBaselineItHolds [

	self assert: (self repository baselineOf: 'Foo') defineClassNamed: 'BaselineOfFoo'
]

{ #category : 'tests' }
MetacelloZipBaselineTest >> testReadsTheBaselineOfAnotherVersion [

	self assert: (self repository baselineOf: 'Bar' atVersion: 'def456') defineClassNamed: 'BaselineOfBar'
]

{ #category : 'tests' }
MetacelloZipBaselineTest >> testSourcesAreInTheUnpackedZip [

	self
		assertCollection: self repository sourceDirectories
		hasSameElements: { (cacheDirectory / 'owner' / 'project' / 'abc123' / 'project-abc123' / 'src') }
]

{ #category : 'running' }
MetacelloZipBaselineTest >> unpackVersion: aVersionName holding: aProjectName [
	"As if the zip of aVersionName was downloaded and unpacked"

	| folderName source package |
	folderName := 'project-' , aVersionName.
	source := cacheDirectory / 'owner' / 'project' / aVersionName / folderName / 'src'.
	package := (source / ('BaselineOf' , aProjectName)) ensureCreateDirectory.
	(source / '.properties') writeStreamDo: [ :stream | stream nextPutAll: '{ #format : #tonel }' ].
	(package / 'package.st') writeStreamDo: [ :stream | stream nextPutAll: 'Package { #name : ''BaselineOf' , aProjectName , ''' }' ].
	(package / ('BaselineOf' , aProjectName , '.class.st')) writeStreamDo: [ :stream |
			stream nextPutAll: ('Class {
	#name : ''BaselineOfFoo'',
	#superclass : ''BaselineOf'',
	#category : ''BaselineOfFoo'',
	#package : ''BaselineOfFoo''
}

{ #category : ''baselines'' }
BaselineOfFoo >> baseline: spec [

	<baseline>
	spec for: #common do: [ spec package: ''Foo'' ]
]
' copyReplaceAll: 'BaselineOfFoo' with: 'BaselineOf' , aProjectName) ].
	MetacelloZipTestRepository downloadCache at: (MetacelloZipTestRepository downloadCacheKey: 'owner/project' version: aVersionName) put: folderName
]
