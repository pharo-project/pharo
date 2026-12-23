"
I run the tests of `MutexTest` on a `Monitor`, because both must protect a critical section in the same way.

My own tests check that two processes never enter together when the termination of a process gives the mutex of the monitor one signal too many.
"
Class {
	#name : 'MonitorAsMutexTest',
	#superclass : 'MutexTest',
	#category : 'Kernel-Extended-Tests-Processes',
	#package : 'Kernel-Extended-Tests',
	#tag : 'Processes'
}

{ #category : 'testing' }
MonitorAsMutexTest class >> shouldInheritSelectors [

	^ true
]

{ #category : 'running' }
MonitorAsMutexTest >> setUp [

	super setUp.
	mutex := Monitor new
]

{ #category : 'tests' }
MonitorAsMutexTest >> testTerminatingWaitingProcessBetweenTwoOwnersShouldNotLetTwoProcessesEnter [
	"When the owner leaves, the first waiting process gets the signal, but the monitor has no owner until this process runs.
	If another waiting process is terminated at this moment, the mutex gets one signal too many."

	| semaphoreToHoldMutex waitingProcesses numberOfProcessesInside |
	numberOfProcessesInside := 0.
	semaphoreToHoldMutex := Semaphore new.
	self fork: [ mutex critical: [ semaphoreToHoldMutex wait ] ] at: Processor activeProcess priority + 1.
	"The waiting processes have a low priority, so they only run when this test waits."
	waitingProcesses := (1 to: 3) collect: [ :index |
		                    self
			                    fork: [
				                    mutex critical: [
					                    numberOfProcessesInside := numberOfProcessesInside + 1.
					                    semaphoreToHoldMutex wait ] ]
			                    at: Processor activeProcess priority - 1 ].
	self waitFor: [ waitingProcesses allSatisfy: [ :process | process isWaiting ] ].

	semaphoreToHoldMutex signal.
	waitingProcesses second terminate.
	self waitFor: [ waitingProcesses first isWaiting and: [ waitingProcesses third isWaiting ] ].

	self assert: numberOfProcessesInside equals: 1
]
