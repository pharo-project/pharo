"
SUnit tests verifying that Monitor upholds the same mutual exclusion and termination guarantees as Mutex.
"
Class {
	#name : 'MonitorAsMutexTest',
	#superclass : 'MutexTest',
	#category : 'Kernel-Extended-Tests-Processes',
	#package : 'Kernel-Extended-Tests',
	#tag : 'Processes'
}

{ #category : 'running' }
MonitorAsMutexTest >> setUp [

	super setUp.
	mutex := Monitor new
]
