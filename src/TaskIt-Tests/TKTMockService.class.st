"
I am a mock service used for testing purposes.
"
Class {
	#name : 'TKTMockService',
	#superclass : 'TKTService',
	#instVars : [
		'isStarted',
		'isShutDown',
		'hasRun'
	],
	#category : 'TaskIt-Tests-Services',
	#package : 'TaskIt-Tests',
	#tag : 'Services'
}

{ #category : 'testing' }
TKTMockService >> hasRun [

	^ hasRun
]

{ #category : 'initialization' }
TKTMockService >> initialize [

	super initialize.
	isStarted := false.
	isShutDown := false.
	hasRun := false
]

{ #category : 'testing' }
TKTMockService >> isShutDown [

	^ isShutDown
]

{ #category : 'testing' }
TKTMockService >> isStarted [

	^ isStarted
]

{ #category : 'accessing' }
TKTMockService >> name [

	^ 'Mock service'
]

{ #category : 'stepping' }
TKTMockService >> setUp [

	isStarted := true
]

{ #category : 'stepping' }
TKTMockService >> stepService [

	hasRun := true
]

{ #category : 'stepping' }
TKTMockService >> tearDown [

	isShutDown := true
]
