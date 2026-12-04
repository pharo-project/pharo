"
A FileTree directory (filetree://) answers the baseline it holds now, read by Monticello, without loading it. Its packages are directories, never .mcz files. Written on a memory file system
"
Class {
	#name : 'MetacelloFileTreeBaselineTest',
	#superclass : 'TestCase',
	#instVars : [
		'directory'
	],
	#category : 'Metacello-Tests',
	#package : 'Metacello-Tests'
}

{ #category : 'running' }
MetacelloFileTreeBaselineTest >> repository [

	^ MCFileTreeRepository new
		  directory: directory;
		  yourself
]

{ #category : 'running' }
MetacelloFileTreeBaselineTest >> setUp [

	super setUp.
	directory := FileSystem memory / 'src'.
	directory ensureCreateDirectory.
	directory / '.filetree' writeStreamDo: [ :stream |
		stream nextPutAll: '{"packageExtension" : ".package", "propertyFileExtension" : ".json" }' ]
]

{ #category : 'tests' }
MetacelloFileTreeBaselineTest >> testAnswersNoBaselineItDoesNotHold [

	self assert: (self repository baselineOf: 'Foo') isNil
]

{ #category : 'tests' }
MetacelloFileTreeBaselineTest >> testReadsTheBaselineItHolds [

	self writeBaselineOfFoo.
	self assert: ((self repository baselineOf: 'Foo') detect: [ :each | each isMethodDefinition ]) selector equals: #baseline:
]

{ #category : 'running' }
MetacelloFileTreeBaselineTest >> writeBaselineOfFoo [

	| package class |
	package := (directory / 'BaselineOfFoo.package') ensureCreateDirectory.
	package / '.filetree' writeStreamDo: [ :stream |
		stream nextPutAll: '{ "separateMethodMetaAndSource" : false, "noMethodMetaData" : true, "useCypressPropertiesFile" : true }' ].
	package / 'properties.json' writeStreamDo: [ :stream | stream nextPutAll: '{ }' ].
	(package / 'monticello.meta') ensureCreateDirectory.
	package / 'monticello.meta' / 'package' writeStreamDo: [ :stream | stream nextPutAll: '(name ''BaselineOfFoo'')' ].
	class := (package / 'BaselineOfFoo.class') ensureCreateDirectory.
	class / 'README.md' writeStreamDo: [ :stream | stream nextPutAll: 'Baseline for Foo' ].
	class / 'properties.json' writeStreamDo: [ :stream |
		stream nextPutAll:
			'{ "super" : "BaselineOf", "category" : "BaselineOfFoo", "classinstvars" : [ ], "pools" : [ ], "classvars" : [ ], "instvars" : [ ], "name" : "BaselineOfFoo", "type" : "normal" }' ].
	(class / 'instance') ensureCreateDirectory.
	class / 'instance' / 'baseline..st' writeStreamDo: [ :stream |
		stream nextPutAll: 'baselines
baseline: spec
	<baseline>
	spec for: #common do: [ spec package: #Foo ]' ]
]
