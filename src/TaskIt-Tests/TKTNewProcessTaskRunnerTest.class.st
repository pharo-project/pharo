Class {
	#name : 'TKTNewProcessTaskRunnerTest',
	#superclass : 'TKTTestCase',
	#category : 'TaskIt-Tests-Kernel',
	#package : 'TaskIt-Tests',
	#tag : 'Kernel'
}

{ #category : 'tests' }
TKTNewProcessTaskRunnerTest >> testNewProcessTaskRunnerExceptionIsHandledByExceptionHandler [
	| runner error deadline |

	runner := TKTNewProcessTaskRunner new.
	runner exceptionHandler: (TKTTestExceptionHandler new).

	error := Error new.
	runner schedule: [ error signal ].

	"Wait until the error is signaled and trapped by the exception handler."
	deadline := Time millisecondClockValue + 5000.
	[ runner exceptionHandler error isNil and: [ Time millisecondClockValue < deadline ] ]
		whileTrue: [ 10 milliSeconds wait ].
	self assert: runner exceptionHandler error equals: error
]

{ #category : 'tests' }
TKTNewProcessTaskRunnerTest >> testNewProcessTaskRunnerRunsInNewProcessEveryTime [

	| runner hashes futures hashesSet |
	self skipOnPharoCITestingEnvironment.
	"this fails randomly on the CI"

	runner := TKTNewProcessTaskRunner new.
	hashes := AtomicSharedQueue new.

	futures := (1 to: 10) collect: [ :i | (runner future: [ Processor activeProcess identityHash ]) onSuccessDo: [ :v | hashes nextPut: v ] ].

	futures do: [ :each | each waitForCompletion: 2 seconds ].

	hashesSet := Set new.
	[ hashes isEmpty ] whileFalse: [ hashesSet add: hashes next ].
	self assert: hashesSet size equals: 10
]

{ #category : 'tests' }
TKTNewProcessTaskRunnerTest >> testNewProcessTaskRunnerRunsNeverInLocalProcess [

	| runner futures hashes |
	runner := TKTNewProcessTaskRunner new.

	futures := (1 to: 10) collect: [ :i | runner future: [ Processor activeProcess identityHash ] ].
	hashes := futures collect: [ :each | each synchronizeTimeout: 5 seconds ].

	self assert: hashes size equals: 10.
	hashes do: [ :each |
		self assert: each ~= Processor activeProcess identityHash ]
]
