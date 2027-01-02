"
I am a mock service used for testing purposes.
"
Class {
	#name : 'TKTMockService',
	#superclass : 'TKTService',
	#instVars : [
		'isStarted',
		'isShutDown',
		'hasRun',
		'startUpSemaphore',
		'stepSemaphore'
	],
	#category : 'TaskIt-Tests-Services',
	#package : 'TaskIt-Tests',
	#tag : 'Services'
}

{ #category : 'accessing' }
TKTMockService >> hasRun [

	^ hasRun
]

{ #category : 'initialization' }
TKTMockService >> initialize [

	super initialize.
	isStarted := false.
	isShutDown := false.
	hasRun := false.
	startUpSemaphore := Semaphore new.
	stepSemaphore := Semaphore new
]

{ #category : 'accessing' }
TKTMockService >> isShutDown [

	^ isShutDown
]

{ #category : 'accessing' }
TKTMockService >> isStarted [

	^ isStarted
]

{ #category : 'accessing' }
TKTMockService >> name [

	^ 'Mock service'
]

{ #category : 'stepping' }
TKTMockService >> setUp [

	isStarted := true.
	startUpSemaphore signal
]

{ #category : 'accessing' }
TKTMockService >> startUpSemaphore [

	^ startUpSemaphore
]

{ #category : 'accessing' }
TKTMockService >> stepSemaphore [

	^ stepSemaphore
]

{ #category : 'stepping' }
TKTMockService >> stepService [

	hasRun := true.
	stepSemaphore signal
]

{ #category : 'stepping' }
TKTMockService >> tearDown [

	isShutDown := true
]
