Class {
	#name : 'TKTParameterizedServiceTest',
	#superclass : 'TKTTestCase',
	#instVars : [
		'service'
	],
	#category : 'TaskIt-Tests-Services',
	#package : 'TaskIt-Tests',
	#tag : 'Services'
}

{ #category : 'running' }
TKTParameterizedServiceTest >> tearDown [

	(service isNotNil and: [ service isRunning ]) ifTrue: [
		service stop waitForCompletion: 5 seconds ].
	super tearDown
]

{ #category : 'tests' }
TKTParameterizedServiceTest >> testServiceExecutesStartUpOnStart [

	| started done |
	started := false.
	done := Semaphore new.
	service := TKTParameterizableService new.
	service name: 'test service'.
	service onSetUpDo: [
		started := true.
		done signal ].
	service start.

	self deny: (done waitTimeoutSeconds: 5).
	self assert: started
]

{ #category : 'tests' }
TKTParameterizedServiceTest >> testServiceExecutesTearDownOnStop [

	| stopped |
	stopped := false.
	service := TKTParameterizableService new.
	service name: 'test service'.
	service onTearDownDo: [ stopped := true ].
	service start.
	(service stop) waitForCompletion: 2 second.

	self assert: stopped
]

{ #category : 'tests' }
TKTParameterizedServiceTest >> testServiceRunsAfterStart [

	| run done |
	run := false.
	done := Semaphore new.
	service := TKTParameterizableService new.
	service name: 'test service'.
	service step: [
		run := true.
		done signal ].
	service start.

	self deny: (done waitTimeoutSeconds: 5).
	self assert: run
]
