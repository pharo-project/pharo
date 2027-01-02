"
I know hot to manipulate contexts and blocks for the fast step through functionality.
"
Class {
	#name : 'FastStepThroughController',
	#superclass : 'Object',
	#instVars : [
		'originalBlocks',
		'newBlocks',
		'homeContext',
		'steppedContext'
	],
	#category : 'Debugger-Model-Core',
	#package : 'Debugger-Model',
	#tag : 'Core'
}

{ #category : 'context operations' }
FastStepThroughController >> buildBlockContext: haltingBlock args: args sender: sender [
	" Create newContext from the originalBlock, and set its argument values if they exist. "

	| newContext |
	newContext := haltingBlock originalBlock asContextWithSender: sender.
	(args isNotNil and: [ haltingBlock originalBlock numArgs > 0 ]) ifTrue: [
		1 to: haltingBlock originalBlock numArgs
			do: [ :i | newContext tempAt: i put: (args at: i) ] ].
	^ newContext
]

{ #category : 'asserting' }
FastStepThroughController >> canCaptureBreakFrom: aContext [
	"Verify that signaling Break from aContext will reach a handler inside the current step
	 rather than jumping past steppedContext (for example from Context>>#evaluateSignal: of an outer on:do:)."

	| handler |
	steppedContext ifNil: [ ^ true ].
	handler := aContext findNextHandlerContext.
	[ handler isNotNil ] whileTrue: [
		(handler exceptionClass handles: Break new) ifTrue: [
			^ (steppedContext hasSender: handler) not ].
		handler := handler nextHandlerContext ].
	^ false
]

{ #category : 'context operations' }
FastStepThroughController >> completeStep: aContext inProcess: aProcess [

	" Enable process interruptions triggered by HaltingBlocks. "
	| newContext previousSteppedContext |
	previousSteppedContext := steppedContext.
	steppedContext := aContext.
	aProcess psValueAt: DebuggerSteppingState soleInstance index put: self.

	" Run until aContext is on top, a return is reached, or an Error is signaled. "
	newContext := [ aProcess completeStep: aContext ]
		ensure: [
			steppedContext := previousSteppedContext.
			aProcess psValueAt: DebuggerSteppingState soleInstance index put: nil ].

	^ newContext
]

{ #category : 'context operations' }
FastStepThroughController >> findContextForMethodHalfIfStepping: aContext [
	" Find the context for the method #haltIfStepping in aContext sender chain, or nil if absent. "

	| ctx |
	ctx := aContext.
	[ ctx isNotNil and: [ ctx method ~~ (HaltingBlock >> #haltIfStepping) ] ]
		whileTrue: [ ctx := ctx sender ].
	^ ctx
]

{ #category : 'context operations' }
FastStepThroughController >> findNextContext: aContext [
	" Build and return a newContext whose closure is the original block. "

	| current haltingBlock newContext args pair |
	aContext ifNil: [ ^ nil ].

	" missing originalBlocks <=> missing haltingBlocks, and missing Halt means there's nothing to do. "
	(originalBlocks isEmpty or: [ (aContext receiver isKindOf: Halt) not ])
		ifTrue: [ ^ aContext ].

	" get the halting block, the argument values, and the context sender to build newContext. "
	current := self findContextForMethodHalfIfStepping: aContext.
	current ifNil: [ ^ aContext ].
	haltingBlock := current receiver.

	pair := self getStackedArguments: current.
	current := pair first.
	args := pair second.

	newContext := self buildBlockContext: haltingBlock args: args sender: current.
	" step into the block "
	newContext stepToSendOrReturn.
	^ newContext
]

{ #category : 'context operations' }
FastStepThroughController >> findSenderOf: aContext withHome: aHomeContext [
	" Find the nearest sender of aContext whose home is aHomeContext. "

	| ctx |
	ctx := aContext sender.
	[ ctx isNotNil and: [ ctx home ~~ aHomeContext ] ]
		whileTrue: [ ctx := ctx sender ].
	^ ctx
]

{ #category : 'context operations' }
FastStepThroughController >> getStackedArguments: aContext [
	" Extract the arguments stacked during the evaluation
	  of haltingBlock in aContext and its HaltingBlock wrapper senders. "

	| args ctx haltingBlock |
	ctx := aContext.
	haltingBlock := aContext receiver.
	args := nil.
	[ ctx isNotNil and: [ ctx receiver == haltingBlock and: [ ctx method methodClass == HaltingBlock ] ] ]
		whileTrue: [
			ctx method selector == #valueWithArguments:
				ifTrue: [ args := ctx tempAt: 1 ].
			ctx method selector == #valueNoContextSwitch:
				ifTrue: [ args := { ctx tempAt: 1 } ].
			ctx := ctx sender ].
	^ { ctx. args }
]

{ #category : 'initialization' }
FastStepThroughController >> initialize [

	super initialize.
	originalBlocks := OrderedCollection new.
	newBlocks := OrderedCollection new
]

{ #category : 'preparation' }
FastStepThroughController >> prepareContextForStepThrough: aContext [
	" Wrap every block from aContext with a HaltingBlock. 
	 Replace references to the originals by the wrappers in aContext. "
	
	| maybeABlock |
	
	"Capture home before stepping because aContext becomes dead on return,
	 which breaks Context>>#home -> #activeHome lookup for clean blocks."
	homeContext := aContext home.
	
	1 to: aContext size do: [ :idx | self updateFullBlocksOf: aContext withIndex: idx ].

	aContext receiver class allSlots do: [ :aSlot |
			maybeABlock := aSlot read: aContext receiver.
			maybeABlock isBlock 
				ifTrue: [ self updateFullBlockOfReceiver: aContext receiver block: maybeABlock slot: aSlot ] ]
]

{ #category : 'cleanup' }
FastStepThroughController >> revertBlocks [

	newBlocks asArray elementsForwardIdentityTo: originalBlocks asArray
]

{ #category : 'asserting' }
FastStepThroughController >> shouldHaltInStepThroughForBlock: aHaltingBlock [
	"We only halt if the block belongs to the same home method (and activation, when non-clean) as the stepped context,
	 and a Break signaled from here will be captured by the stepping handler."

	^ aHaltingBlock compiledBlock method == homeContext home method method
		and: [ (aHaltingBlock home isNil or: [ aHaltingBlock home == homeContext home ])
		and: [ self canCaptureBreakFrom: thisContext ] ]
]

{ #category : 'preparation' }
FastStepThroughController >> transformBlock: originalBlock [

	| blockIndex newBlock |
	originalBlock class == HaltingBlock ifTrue: [ ^ originalBlock ].
	(blockIndex := originalBlocks indexOf: originalBlock) > 0 
		ifTrue: [ ^ newBlocks at: blockIndex ].

	newBlock := HaltingBlock new
		            originalBlock: originalBlock;
		            yourself.

	originalBlocks add: originalBlock.
	newBlocks add: newBlock.

	^ newBlock
]

{ #category : 'preparation' }
FastStepThroughController >> updateFullBlockOfReceiver: aReceiver block: originalBlock slot: aSlot [

	aSlot write: (self transformBlock: originalBlock) to: aReceiver
]

{ #category : 'preparation' }
FastStepThroughController >> updateFullBlocksOf: aContext withIndex: anIndex [

	| originalBlock |
	originalBlock := aContext at: anIndex.
	originalBlock isBlock ifFalse: [ ^ self ].

	aContext at: anIndex put: (self transformBlock: originalBlock)
]
