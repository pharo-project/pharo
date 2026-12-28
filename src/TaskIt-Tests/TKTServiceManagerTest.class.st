Class {
	#name : 'TKTServiceManagerTest',
	#superclass : 'TKTTestCase',
	#category : 'TaskIt-Tests-Services',
	#package : 'TaskIt-Tests',
	#tag : 'Services'
}

{ #category : 'tests' }
TKTServiceManagerTest >> testCannotStartTwoServicesWithSameName [
	| service newService |
	[
		service := TKTParameterizableService new.
		service name: 'test'.
		service step: [ 100 milliSeconds wait ].
		service start.
		newService := TKTParameterizableService new.
		newService name: 'test'.
		newService step: [ 100 milliSeconds wait ].
		self should: [ newService start ] raise: Error ]
		ensure: [
			service ifNotNil: [ service stop waitForCompletion: 5 seconds ].
			newService ifNotNil: [ [ newService stop waitForCompletion: 5 seconds ] onErrorDo: [ ] ] ]
]

{ #category : 'tests' }
TKTServiceManagerTest >> testServiceIsExecutedMultipleTimes [

	| executed service done |
	executed := 0.
	done := Semaphore new.

	service := TKTParameterizableService new.
	service name: 'test'.
	service step: [
		executed := executed + 1.
		executed = 2 ifTrue: [ done signal ] ].
	service start.
	[
		self deny: (done waitTimeoutSeconds: 5).
		self assert: executed > 1 ]
		ensure: [ service stop waitForCompletion: 5 seconds ]
]

{ #category : 'tests' }
TKTServiceManagerTest >> testStopServiceStopsUnderlyingWorker [

	| executed service |
	executed := 0.

	service := TKTParameterizableService new.
	service name: 'test'.
	service step: [ executed := executed + 1 ].
	service start.
	service stop waitForCompletion: 5 seconds.

	self deny: service worker isRunning
]
