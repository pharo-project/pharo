Class {
	#name : 'TKTSubclassServiceTest',
	#superclass : 'TKTTestCase',
	#instVars : [
		'service'
	],
	#category : 'TaskIt-Tests-Services',
	#package : 'TaskIt-Tests',
	#tag : 'Services'
}

{ #category : 'running' }
TKTSubclassServiceTest >> tearDown [

	(service isNotNil and: [ service isRunning ]) ifTrue: [
		service stop waitForCompletion: 5 seconds ].
	super tearDown
]

{ #category : 'tests' }
TKTSubclassServiceTest >> testServiceExecutesStartUpOnStart [

	service := TKTMockService new.
	service start.

	self deny: (service startUpSemaphore waitTimeoutSeconds: 5).

	self assert: service isStarted
]

{ #category : 'tests' }
TKTSubclassServiceTest >> testServiceExecutesTearDownOnStop [

	service := TKTMockService new.
	service start.
	service stop waitForCompletion: 5 seconds.

	self assert: service isShutDown
]

{ #category : 'tests' }
TKTSubclassServiceTest >> testServiceRunsAfterStart [

	service := TKTMockService new.
	service start.

	self deny: (service stepSemaphore waitTimeoutSeconds: 5).

	self assert: service hasRun
]
