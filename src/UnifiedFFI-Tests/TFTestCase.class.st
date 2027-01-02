Class {
	#name : 'TFTestCase',
	#superclass : 'ParametrizedTestCase',
	#instVars : [
		'runner'
	],
	#category : 'UnifiedFFI-Tests-Tests',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Tests'
}

{ #category : 'building suites' }
TFTestCase class >> testParameters [

	^ ParametrizedTestMatrix new
		forSelector: #runner 
		addOptions: { 
			[ TFSameThreadRunner uniqueInstance ]. 
			[ TFWorker named: 'fortest-', UUID new asString ]. 
		}
]

{ #category : 'accessing' }
TFTestCase >> libraryPath [

	OSPlatform current isUnix ifTrue: [ ^ 'libTestLibrary.so' ].
	OSPlatform current isMacOS ifTrue: [ ^ 'libTestLibrary.dylib' ].
	OSPlatform current isWindows ifTrue: [ ^ 'TestLibrary.dll' ].

	self error: 'Unsupported Platform'
]

{ #category : 'accessing' }
TFTestCase >> longCallout: seconds [

	| fun |
	fun := TFExternalFunction
		name: 'longCallout'
		moduleName: self libraryPath
		definition: (TFFunctionDefinition
			parameterTypes: { TFBasicType sint32 }
			returnType: TFBasicType sint32).

	^ runner invokeFunction: fun withArguments: { seconds }
]

{ #category : 'running' }
TFTestCase >> runCaseManaged [

	"Skipping in running on an old VM"
	TFFIBackend isAvailable ifFalse: [ ^ self skip ].

	super runCaseManaged
]

{ #category : 'accessing' }
TFTestCase >> runner [
	^ runner
]

{ #category : 'accessing' }
TFTestCase >> runner: aWorker [

	runner := aWorker
]

{ #category : 'tests' }
TFTestCase >> shortCallout [
	| fun |
	fun := TFExternalFunction
		name: 'shortCallout'
		moduleName: self libraryPath
		definition:
			(TFFunctionDefinition
				parameterTypes: {}
				returnType: TFBasicType sint32).

	^ runner invokeFunction: fun
]
