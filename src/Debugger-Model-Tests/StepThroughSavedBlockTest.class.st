"
I test step through in a saved block: a block that runs after the method that defines it has returned, so that its home context is dead.

For example, `savePrintString` saves `[ self printString size ]` and returns. Then `evaluateSavedBlock` evaluates it. Step through on `printString` must stop at `size`, in the block.
"
Class {
	#name : 'StepThroughSavedBlockTest',
	#superclass : 'DebuggerTest',
	#instVars : [
		'savedBlock',
		'wasFastStepThrough'
	],
	#category : 'Debugger-Model-Tests-Core',
	#package : 'Debugger-Model-Tests',
	#tag : 'Core'
}

{ #category : 'asserting' }
StepThroughSavedBlockTest >> assertIsAtSend: aSelector [

	self assert: self currentNode isMessage.
	self assert: self currentNode selector equals: aSelector
]

{ #category : 'asserting' }
StepThroughSavedBlockTest >> assertStepThroughReturnsToCaller [
	"The debugger is at the end of the saved block."

	self assert: session interruptedContext closure identicalTo: savedBlock.
	session stepThrough.
	self assert: session interruptedContext method equals: self class >> #evaluateSavedBlock
]

{ #category : 'asserting' }
StepThroughSavedBlockTest >> assertStepThroughStaysInPrintStringBlock [

	self stepIntoSavedBlock.
	#( printString size ) do: [ :selector |
		self assert: session interruptedContext closure identicalTo: savedBlock.
		self assertIsAtSend: selector.
		session stepThrough ].
	self assertStepThroughReturnsToCaller
]

{ #category : 'asserting' }
StepThroughSavedBlockTest >> assertStepThroughStopsInLoopAtSend: aSelector [
	"The debugger stops in the inner block for each of the two elements, then goes back to the saved block."

	self stepIntoSavedBlock.
	self stepThroughUntilSend: #do:.
	session stepThrough.
	#( 1 2 ) do: [ :element |
		self assert: session interruptedContext arguments equals: { element }.
		self assertIsAtSend: aSelector.
		session stepThrough.
		self assert: session interruptedContext arguments equals: { element }.
		session stepThrough ].
	self assertStepThroughReturnsToCaller
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> currentNode [

	| current |
	current := session interruptedContext.
	^ current method sourceNodeForPC: current pc
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> evaluateSavedBlock [

	^ savedBlock value
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> saveElement: anInteger [

	^ anInteger
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> saveEvaluationOf: aTest [

	savedBlock := [ aTest ifNotNil: [ aTest evaluateSavedBlock ] ]
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> saveLoop [

	savedBlock := [ #( 1 2 ) do: [ :each | self saveElement: each ] ]
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> saveLoopWithCleanBlock [

	savedBlock := [ #( 1 2 ) do: [ :each | each printString ] ]
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> savePrintString [

	savedBlock := [ self printString size ]
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> savePrintStringInCleanBlock [

	savedBlock := [ 42 printString size ]
]

{ #category : 'running' }
StepThroughSavedBlockTest >> setUp [

	super setUp.
	wasFastStepThrough := DebugSession fastStepThroughMode.
	DebugSession fastStepThroughMode: false
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> stepIntoSavedBlock [

	self settingUpSessionAndProcessAndContextForBlock: [ self evaluateSavedBlock ].
	[ session interruptedContext closure == savedBlock ] whileFalse: [ session stepInto ]
]

{ #category : 'helpers' }
StepThroughSavedBlockTest >> stepThroughUntilSend: aSelector [

	[ self currentNode isMessage and: [ self currentNode selector == aSelector ] ] whileFalse: [
		self assert: session interruptedContext closure identicalTo: savedBlock.
		session stepThrough ]
]

{ #category : 'running' }
StepThroughSavedBlockTest >> tearDown [

	DebugSession fastStepThroughMode: wasFastStepThrough.
	super tearDown
]

{ #category : 'tests' }
StepThroughSavedBlockTest >> testStepThroughDoesNotStopInSameBlockOfOtherObject [
	"The other object saved its block in another activation of the same method."

	self saveEvaluationOf: (self class new saveEvaluationOf: nil).
	self stepIntoSavedBlock.
	self stepThroughUntilSend: #evaluateSavedBlock.
	session stepThrough.
	self assertStepThroughReturnsToCaller
]

{ #category : 'tests' }
StepThroughSavedBlockTest >> testStepThroughMessagesOfSavedBlock [

	self savePrintString.
	self assertStepThroughStaysInPrintStringBlock
]

{ #category : 'tests' }
StepThroughSavedBlockTest >> testStepThroughMessagesOfSavedCleanBlock [
	"A clean block does not know its home."

	self savePrintStringInCleanBlock.
	self assertStepThroughStaysInPrintStringBlock
]

{ #category : 'tests' }
StepThroughSavedBlockTest >> testStepThroughStopsInBlockOfSavedBlock [

	self saveLoop.
	self assertStepThroughStopsInLoopAtSend: #saveElement:
]

{ #category : 'tests' }
StepThroughSavedBlockTest >> testStepThroughStopsInCleanBlockOfSavedBlock [

	self saveLoopWithCleanBlock.
	self assertStepThroughStopsInLoopAtSend: #printString
]
