"
The examples that InstructionStreamSteppingTest steps through.
"
Class {
	#name : 'ClassUsedInInstructionStreamSteppingTest',
	#superclass : 'SuperClassUsedInInstructionStreamSteppingTest',
	#instVars : [
		'expectedValue',
		'aProcess'
	],
	#category : 'Debugger-Model-Tests-Core',
	#package : 'Debugger-Model-Tests',
	#tag : 'Core'
}

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> aMethodSuspendedBeforeTheTerminateOfAnotherProcess [

	Processor activeProcess suspend.

	aProcess terminate.

	expectedValue := 42
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> aMethodWithHalt [

	<haltOrBreakpointForTesting>

	Processor activeProcess suspend.
	self halt
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> aMethodWithMNU [
	<ignoreNotImplementedSelectors: #(iAmAnMNUMessage)>
	thisProcess suspend.
	self iAmAnMNUMessage
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> aMethodWithSuspendAndReturnANumber [

	Processor activeProcess suspend.
	^ 42
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> aSuperMethod: anInteger with: anotherInteger [

	^ self error
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> callingAMethodSuspendedBeforeTheTerminateOfAnotherProcess [

	self aMethodSuspendedBeforeTheTerminateOfAnotherProcess
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> callingAMethodWithHalt [

	self aMethodWithHalt
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> callingAMethodWithMNU [

	self aMethodWithMNU
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> callingAMethodWithSuspendAndReturnANumber [

	^ self aMethodWithSuspendAndReturnANumber
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> expectedValue [

	^ expectedValue
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> methodWithASuperBlock [

	^ [ super aSuperMethod: 1 with: 2 ]
]

{ #category : 'examples' }
ClassUsedInInstructionStreamSteppingTest >> methodWithASuperBlockWithoutArguments [

	^ [ super yourself ]
]

{ #category : 'accessing' }
ClassUsedInInstructionStreamSteppingTest >> process: aValue [

	aProcess := aValue
]
