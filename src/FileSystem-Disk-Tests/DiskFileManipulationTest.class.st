Class {
	#name : 'DiskFileManipulationTest',
	#superclass : 'FileManipulationTest',
	#instVars : [
		'tempRoot'
	],
	#category : 'FileSystem-Disk-Tests-Base',
	#package : 'FileSystem-Disk-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
DiskFileManipulationTest >> root [

	^ tempRoot ifNil: [
		  tempRoot := (FileLocator temp asFileReference / ('pharo-DiskFileManipulationTest-' , UUID new asString36))
			              ensureCreateDirectory;
			              yourself ]
]

{ #category : 'running' }
DiskFileManipulationTest >> tearDown [

	tempRoot ifNotNil: [ tempRoot ensureDeleteAll ].
	super tearDown
]
