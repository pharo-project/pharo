"
A DebugSession models a debugging session. It contains the interrupted context and process. Its main goal is to handle debugger actions such as restart or stepInto, as well as recompilation of methods. It is the model used as an input to a ui.

As it is just a model it does not contain any information related to the ui. For example, it does not know what a selection in the ui is. It is the job of the ui to maintain the selection and call this session with the proper context.

To create sessions use the method 'process: aProcess context: aContext'. aContext must be a context belonging to aProcess, and aProcess must be an interrupted process.

Instance Variables
	name:
	interruptedContext: Context
	interruptedProcess: Process
	errorWasInUIProcess: Boolean
	
interruptedContext
is the context which sent the signal message that eventually raised the exception that invoked the debugger. It can be different from the suspendedContext of the interruptedProcess, which is the top (“hot”) context the interruptedProcess’s context chain.
Why interruptedContext is different from the suspendedContext of the interruptedProcess:
Because the exception system is implemented in Pharo, the handling of the initial signal (eg in Object>>#halt), all the way to opening a debugger, is itself Pharo code, and exists as activations from suspendedContext to interruptedContext.  The debugger, with help from the exception system, carefully hides this processing from the programmer.  If it did not we would have to wade through many activations before we found where the exception occurred. When a process is interrupted by control period things are different.  Here, another process handles opening the debugger and suspendedContext and interruptedContext are the same.



"
Class {
	#name : 'DebugSession',
	#superclass : 'Object',
	#instVars : [
		'name',
		'interruptedContext',
		'interruptedProcess',
		'exception',
		'stepThroughController',
		'debugCallBack'
	],
	#classVars : [
		'FastStepThroughMode',
		'LogDebuggerStackToFile'
	],
	#classInstVars : [
		'contextModelClass'
	],
	#category : 'Debugger-Model-Core',
	#package : 'Debugger-Model',
	#tag : 'Core'
}

{ #category : 'accessing' }
DebugSession class >> contextModelClass [

	^ contextModelClass ifNil: [ self defaultContextModelClass ]
]

{ #category : 'accessing' }
DebugSession class >> contextModelClass: anObject [

	contextModelClass := anObject
]

{ #category : 'accessing' }
DebugSession class >> defaultContextModelClass [

	^ DebugContext
]

{ #category : 'accessing' }
DebugSession class >> fastStepThroughMode [

	^ FastStepThroughMode ifNil: [ FastStepThroughMode := false ]
]

{ #category : 'accessing' }
DebugSession class >> fastStepThroughMode: aBoolean [

	^ FastStepThroughMode := aBoolean
]

{ #category : 'settings' }
DebugSession class >> fastStepThroughModeSettingOn: aBuilder [

	<systemsettings>
	(aBuilder setting: #fastStepThroughMode)
		label: 'Enable the fast step through mode';
		target: self;
		parentName: #debugging;
		defaultValue: false;
		description:
			'If enabled, the debugger will perform step through operations using halting blocks. This implementation is more efficient than the original one based on interpreter steps'
]

{ #category : 'accessing' }
DebugSession class >> logDebuggerStackToFile [
	^ LogDebuggerStackToFile 
		ifNil: [ LogDebuggerStackToFile := false ]
]

{ #category : 'accessing' }
DebugSession class >> logDebuggerStackToFile: aBoolean [
	LogDebuggerStackToFile := aBoolean
]

{ #category : 'instance creation' }
DebugSession class >> named: aString on: aProcess startedAt: aContext [

	^ self new
		  name: aString;
		  process: aProcess context: aContext
]

{ #category : 'accessing' }
DebugSession >> blockContextNotFoundForMethod: aMethod withSourceCode: sourceCode inContext: aContext [

	| result newMethod |
	result := self debugCallBack wantsToBroweAndRecompileMethodNotFoundInStack: aMethod. 
	
	"possible return values are true | false | nil"
	result ifNil: [ ^ self ].
	result ifFalse: [ ^ self ].
	
	newMethod := aContext recompileCurrentMethodTo: sourceCode notifying: nil inSession: self.
	newMethod ifNotNil: [ aContext browseMethod: newMethod ]
]

{ #category : 'callbacks' }
DebugSession >> chooseTraitOverwriteFor: aClass trait: aTrait [
	"call back method to avoid dependencies in debugger-model"
	"By default, it returns aClass"

	^ aClass
]

{ #category : 'debugging actions' }
DebugSession >> clear [
	"If after resuming the process the user does plan to reuse this session with
	the same process, it should call this method."

	exception := nil.
	interruptedProcess := nil.
	self updateContextTo: nil
]

{ #category : 'debugging actions' }
DebugSession >> completeTo: aContext [
	"Send the selected message in selectedContext, and take control in
	the method invoked to allow further step or send."

	interruptedProcess completeTo: aContext.
	self updateContextTo: (self stepToFirstInterestingBytecodeIn: interruptedProcess).
]

{ #category : 'accessing' }
DebugSession >> context [

	^ interruptedContext
]

{ #category : 'accessing' }
DebugSession >> createModelForContext: aContext [

	^ (self class contextModelClass forContext: aContext)
]

{ #category : 'accessing' }
DebugSession >> debugCallBack [

	^ debugCallBack
]

{ #category : 'accessing' }
DebugSession >> debugCallBack: anObject [

	debugCallBack := anObject
]

{ #category : 'accessing' }
DebugSession >> exception [

	^ (thisProcess
		   evaluate: [ LocalProcessException value ]
		   onBehalfOf: interruptedProcess) ifNil: [ exception ]
]

{ #category : 'accessing' }
DebugSession >> exception: anObject [
	exception := anObject
]

{ #category : 'debugging actions' }
DebugSession >> fastStepThrough: aContext [
	"Send messages until you return to aContext.
	 Used to step into a block in the method."

	| ctrl originContext targetContext homeContext |
	ctrl := self stepThroughController.

	aContext stepIntoQuickMethod: false.
	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].
	"Capture home before stepping because aContext becomes dead on return,
	 which breaks Context>>#home -> #activeHome lookup for clean blocks."
	homeContext := aContext home.
	"Wrap blocks in aContext with HaltingBlocks"
	ctrl prepareContextForStepThrough: aContext.

	originContext := ctrl completeStep: aContext inProcess: interruptedProcess.
	(aContext isDead
		and: [ originContext isNotNil
		and: [ originContext == interruptedProcess suspendedContext
		and: [ originContext home ~~ homeContext ] ] ]) ifTrue: [
		(ctrl findSenderOf: originContext withHome: homeContext) ifNotNil: [ :targetHome |
			originContext := ctrl completeStep: targetHome inProcess: interruptedProcess ] ].

	targetContext := ctrl findNextContext: originContext.

	targetContext ~~ originContext ifTrue: [
		"Step through entered a block"
		interruptedProcess suspendedContext: targetContext.
		self updateContextTo: targetContext.
		^ self ].

	interruptedProcess isTerminated ifTrue: [
		aContext terminateTo: nil.
		^ self ].

	originContext == interruptedProcess suspendedContext
		ifTrue: [ self updateContextTo: (self stepToFirstInterestingBytecodeIn: interruptedProcess) ]
		ifFalse: [ self updateContextTo: originContext ]
]

{ #category : 'evaluating' }
DebugSession >> implement: aMessage classified: aSymbol inClass: aClass forContext: aContext [

	aClass compile: (DynamicMessageImplementor for: aMessage in: aClass) value classified: aSymbol.

	aContext privRefreshWith: (aClass lookupSelector: aMessage selector).
	aContext method numArgs > 0 ifTrue: [ aMessage arguments withIndexDo: [ :arg :index | aContext tempAt: index put: arg ] ].

	self updateContextTo: aContext
]

{ #category : 'callbacks' }
DebugSession >> informCannotRecompileWithDifferentSelector [ 

	"Do nothing. There are no notifications by default"
]

{ #category : 'callbacks' }
DebugSession >> informCannotRewindStack [

	"Do nothing. There are no notifications by default"
]

{ #category : 'initialization' }
DebugSession >> initialize [

	super initialize.

	debugCallBack := self
]

{ #category : 'accessing' }
DebugSession >> interruptedContext [

	^ interruptedContext
]

{ #category : 'accessing' }
DebugSession >> interruptedProcess [

	^ interruptedProcess
]

{ #category : 'testing' }
DebugSession >> isContextPostMortem: selectedContext [
	"return whether we're inspecting a frozen exception without a process attached"
	| suspendedContext |
	suspendedContext := interruptedProcess suspendedContext.
	suspendedContext ifNil: [ ^ false ].
	^ (suspendedContext hasContext: selectedContext) not
]

{ #category : 'testing' }
DebugSession >> isInterruptedContextATest [

	^ (self isTestObject: self interruptedContext receiver) and: [ self isTestMethod: self interruptedContext method of: self interruptedContext receiver ]
]

{ #category : 'testing' }
DebugSession >> isInterruptedContextDoesNotUnderstand [

	^ self interruptedContext selector == #handleDoesNotUnderstand:to:
]

{ #category : 'context' }
DebugSession >> isLatestContext: aContext [
  	^ interruptedProcess suspendedContext == aContext
]

{ #category : 'testing' }
DebugSession >> isTestMethod: aCompiledMethod of: aTestCase [

	^ aCompiledMethod selector = aTestCase selector
]

{ #category : 'testing' }
DebugSession >> isTestObject: anObject [

	"I'm not sure this is the best way to doit because it creates a coupling with TestCase, but due that SUnit is part of the core I think it is not bad after all - Hernan'"
	^ anObject isKindOf: TestCase
]

{ #category : 'logging' }
DebugSession >> logStackToFileIfNeeded [
	self class logDebuggerStackToFile ifFalse: [ ^self ].

	[[Smalltalk logError: name inContext: interruptedContext  ] onErrorDo: [ ]]
		valueWithinMilliseconds: 100 
		onTimeout: [  ]
]

{ #category : 'accessing' }
DebugSession >> name [
	^ name
]

{ #category : 'accessing' }
DebugSession >> name: aString [
	name := aString
]

{ #category : 'context' }
DebugSession >> pcRangeForContext: aContext [
	"Answer the indices in the source code for the method corresponding to
	aContext's program counter value."

	(aContext isNil or: [ aContext isDead ])
		ifTrue: [ ^ 1 to: 0 ].
	^ aContext pcRangeContextIsActive: (self isLatestContext: aContext)
]

{ #category : 'debugging actions' }
DebugSession >> peelToFirstLike: aContext [
	"Peel the stack back to the second occurance of the currently selected message.  Very useful for an infinite recursion.  Gets back to the second call so you can see one complete recursion cycle, and how it was called at the beginning.  Also frees a lot of space!"

	| ctxt |
	self flag: 'should be called only on the selected context'.
	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].

	ctxt := interruptedProcess popTo: aContext findSecondToOldestSimilarSender.
	self updateContextTo: ctxt
]

{ #category : 'private' }
DebugSession >> prepareTestToRunAgain [

	self interruptedContext receiver prepareToRunAgain
]

{ #category : 'accessing' }
DebugSession >> process [
	^ interruptedProcess
]

{ #category : 'initialization' }
DebugSession >> process: aProcess context: aContext [
	"aProcess stepToSendOrReturn"
	"aProcess isSuspended ifTrue: [ aProcess stepToSendOrReturn ]"

	interruptedProcess := aProcess.
	interruptedContext ifNil: [ interruptedContext := aContext ]
]

{ #category : 'debugging actions' }
DebugSession >> recompileMethodTo: aString inContext: aContext notifying: aNotifyer [
	"The retrieved information has changed and its source must now be updated.
	 In this case, the retrieved information is the method of the given context.
	 NOTE: I am letting this method as a 'weak deprecate', but it should not be used 
	 as it plugs UI concerns (the confirm call) deep down the debugging mechanism.
	 Please use DebugSession>>recompileMethodTo:inContext:notifying:force: instead"
	| force |

	force := false.
	^ [ 
		self 
			recompileMethodTo: aString
			inContext: aContext 
			notifying: aNotifyer 
			force: force ] 
		on: DebugAttemptToRewindPostMortemError 
		do: [ :e | 
			force := ConfirmationRequest signal: 'Can not rewind post mortem context for new method.\ Accept anyway ?' withCRs.
			force ifTrue: [ e retry ].
			false ]
]

{ #category : 'debugging actions' }
DebugSession >> recompileMethodTo: sourceCode inContext: aContext notifying: aNotifyer force: aBoolean [
	"The retrieved information has changed and its source must now be updated.
	 In this case, the retrieved information is the method of the given context."

	| newMethod recompilationContext canRewind |
	canRewind := (self isContextPostMortem: self interruptedContext) not.
	canRewind ifFalse: [ aBoolean ifFalse: [ DebugAttemptToRewindPostMortemError signal ] ].

	recompilationContext := (self createModelForContext: aContext) locateClosureHomeWithContent: sourceCode inSession: self.
	recompilationContext ifNil: [ ^ false ].

	newMethod := (self createModelForContext: recompilationContext)
		             recompileCurrentMethodTo: sourceCode
		             notifying: aNotifyer
		             inSession: self.
	newMethod ifNil: [ ^ false ].

	(self isContextPostMortem: self interruptedContext) ifFalse: [
		self rewindContextToMethod: newMethod fromContext: recompilationContext ].

	^ true
]

{ #category : 'debugging actions' }
DebugSession >> restart: aContext [
	"Proceed from the initial state of selectedContext."

	"Closing now depends on a setting (RestartAlsoProceeds class variable) --> not supported in this version"

	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].

	"Issue 3015 - Hernan"
	self isInterruptedContextATest ifTrue: [ self prepareTestToRunAgain ].
	self unwindAndRestartToContext: aContext
]

{ #category : 'debugging actions' }
DebugSession >> resume [
	"Proceed execution of the receiver's model, starting after the expression at
	which an interruption occurred."

	"If the user of this session does not plan to reuse it, it should call 'self clean' "

	Smalltalk okayToProceedEvenIfSpaceIsLow ifFalse: [ ^ self ].
	(self isContextPostMortem: self interruptedContext) ifTrue: [ ^ self ].
	self resumeProcess
]

{ #category : 'debugging actions' }
DebugSession >> resume: aValue [
	"Proceed execution of the receiver's model, starting after the expression at
	which an interruption occurred."

	"If the user of this session does not plan to reuse it, it should call 'self clean' "

	Smalltalk okayToProceedEvenIfSpaceIsLow ifFalse: [ ^ self ].
	(self isContextPostMortem: self interruptedContext) ifTrue: [ ^ self ].
	self resumeProcessWithValue: aValue
]

{ #category : 'private' }
DebugSession >> resumeInterruptedProcess [

	interruptedProcess resume
]

{ #category : 'private' }
DebugSession >> resumeProcess [
	"Make sure the interrupted process is restored properly and restart the low space handler"

	interruptedProcess isTerminated ifFalse: [
		^ self resumeInterruptedProcess ].

	"restart low space handler"
	Smalltalk installLowSpaceWatcher
]

{ #category : 'private' }
DebugSession >> resumeProcessWithValue: aValue [
	"Make sure the interrupted process is restored properly and restart the low space handler"

	self returnValue: aValue from: interruptedProcess suspendedContext.
	self resumeProcess
]

{ #category : 'debugging actions' }
DebugSession >> returnValue: anObject from: aContext [
	"Force a return of a given value to the previous context!"

	| previous |
	self flag: 'should be called only on the selected context. WHY?'.
	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].

	previous := aContext sender.
	"self resetContext: previous."
	interruptedProcess popTo: previous value: anObject.
	self updateContextTo: previous
]

{ #category : 'evaluating' }
DebugSession >> rewindContextToMethod: aMethod fromContext: aContext [
	"this method is typically to be used after a hot compilation of a method from the stack.
	in order to return to the context containg the compiled method."

	| ctxt |
	ctxt := interruptedProcess popTo: aContext.

	ctxt == aContext
		ifFalse: [ self debugCallBack informCannotRewindStack ]
		ifTrue: [
				interruptedProcess restartTopWith: aMethod.
				self stepToFirstInterestingBytecodeIn: interruptedProcess ].
	self updateContextTo: ctxt.
	self isInterruptedContextATest ifTrue: [ self prepareTestToRunAgain ]
]

{ #category : 'debugging actions' }
DebugSession >> runToSelection: selectionInterval inContext: aContext [
	"Attempt to step over instructions in selectedContext until the
	execution reaches the selected instruction. This happens when the
	program counter passes the begining of selectionInterval.

	A not nill and valid interval is expected."

	(self pcRangeForContext: aContext) first >= selectionInterval first
		ifTrue: [ ^self ].
	self stepOver: aContext.
	[ aContext == self interruptedContext and: [ (self pcRangeForContext: aContext) first < selectionInterval first ] ]
		whileTrue: [ self stepOver: aContext ]
]

{ #category : 'accessing' }
DebugSession >> selectedCodeRangeForContext: selectedContext [

	^ self pcRangeForContext: selectedContext
]

{ #category : 'logging' }
DebugSession >> signalDebuggerError: anError [

	DebuggerEmergencyLogger new logError: anError forSession: self
		
]

{ #category : 'accessing' }
DebugSession >> stack [

	^ interruptedContext stack
]

{ #category : 'accessing' }
DebugSession >> stackOfSize: size [

	^ interruptedContext stackOfSize: size
]

{ #category : 'debugging actions' }
DebugSession >> stepInto [

	self stepInto: interruptedContext
]

{ #category : 'debugging actions' }
DebugSession >> stepInto: aContext [
	"Send the selected message in selectedContext, and take control in
	the method invoked to allow further step or send."

	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].

	interruptedProcess step: aContext.
	self updateContextTo: (self stepToFirstInterestingBytecodeIn: interruptedProcess)
]

{ #category : 'debugging actions' }
DebugSession >> stepIntoUntil: aBlock [
	[ aBlock cull: interruptedContext ]
		whileFalse: [ self stepInto: interruptedContext ]
]

{ #category : 'debugging actions' }
DebugSession >> stepOver [

	self stepOver: interruptedContext
]

{ #category : 'debugging actions' }
DebugSession >> stepOver: aContext [
	"Send the selected message in selectedContext, and regain control
	after the invoked method returns."

	| newContext |
	aContext stepIntoQuickMethod: false.
	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].

	newContext := interruptedProcess completeStep: aContext.
	self updateContextTo: (newContext == aContext
		 ifTrue: [ self stepToFirstInterestingBytecodeIn: interruptedProcess ]
		 ifFalse: [ newContext ])
]

{ #category : 'debugging actions' }
DebugSession >> stepThrough [

	self stepThrough: interruptedContext
]

{ #category : 'debugging actions' }
DebugSession >> stepThrough: aContext [
	"Send messages until you return to selectedContext.
	 Used to step into a block in the method."

	self class fastStepThroughMode ifTrue: [ ^ self fastStepThrough: aContext ].

	aContext stepIntoQuickMethod: false.
	(self isContextPostMortem: aContext) ifTrue: [ ^ self ].

	interruptedProcess stepToHome: aContext.
	self updateContextTo: (self stepToFirstInterestingBytecodeIn: interruptedProcess)
]

{ #category : 'accessing' }
DebugSession >> stepThroughController [
	^ stepThroughController ifNil: [
		  stepThroughController := FastStepThroughController new ]
]

{ #category : 'private' }
DebugSession >> stepToFirstInterestingBytecodeIn: aProcess [
	"After a restart of a method activation step to the first
	bytecode instruction that is of interest for the debugger.

	In this case step until a bytecode that causes a context switch,
	as otherwise one will have to press may time step into without
	seeing any visible results."

	"If we are are stepping into a quick method,
	make sure that we step correctly over the first primitive bytecode"

	| suspendedContext |
	suspendedContext := aProcess suspendedContext.
	(suspendedContext method isQuick and: [
		 suspendedContext pc == suspendedContext method initialPC ])
		ifTrue: [ ^ suspendedContext updatePCForQuickPrimitiveRestart ].

	^ Processor activeProcess
		  evaluate: [
			  | newContext |
			  newContext := self stepToFirstInterestingBytecodeInContext: aProcess suspendedContext.
			  aProcess suspendedContext: newContext.
			  newContext ]
		  onBehalfOf: aProcess
]

{ #category : 'private' }
DebugSession >> stepToFirstInterestingBytecodeInContext: aContext [

	| bytecodeInterpreter context debugInfo |
	aContext isDead ifTrue: [
		self error: 'Cannot step into dead context' ].

	debugInfo := aContext method debugInfo.
	bytecodeInterpreter := InstructionStream
		                       on: aContext method
		                       pc: aContext pc.
	[ debugInfo shouldStopAt: aContext pc ] whileFalse: [
			context := bytecodeInterpreter interpretNextInstructionFor:
				           aContext.
			context == aContext ifFalse: [ "Caused all non-send, non-store, non-return instructions
				that may activate a method. This is today the case of mustBeBoolean.
				
				If a mustBeBoolean has been activated, we need to change contexts"
				^ context ] ].

	^ aContext
]

{ #category : 'accessing' }
DebugSession >> suspendedContext: aContext [ 
	
	interruptedContext := aContext
]

{ #category : 'debugging actions' }
DebugSession >> terminate [
	"Action that needs to be executed after the window containing this debug session is closed,
	in order to terminate the right process."

	self interruptedProcess ifNil: [ ^ self ].
	
	"Assume the user closed the debugger. 
	Simply kill the interrupted process."
	
	(exception isKindOf: MessageNotUnderstood)
		ifTrue: [ exception stopResendingMessage ].
	
	self interruptedProcess terminate.
	self clear.
	Smalltalk installLowSpaceWatcher "restart low space handler"
]

{ #category : 'evaluating' }
DebugSession >> unwindAndRestartToContext: aContext [

	| ctx |
	ctx := interruptedProcess popTo: aContext.
	ctx == aContext ifTrue: [ "Only restart the process if the stack was unwind"
		interruptedProcess restartTop.
		self stepToFirstInterestingBytecodeIn: interruptedProcess ].
	self flag: 'Should a warning be displayed if the the unwind failed?'.
	self updateContextTo: aContext
]

{ #category : 'context' }
DebugSession >> updateContextTo: aContext [

	interruptedContext := aContext
]

{ #category : 'updating' }
DebugSession >> updateWithContext: newContext fromProcess: aProcess [

	self process: aProcess context: newContext
]

{ #category : 'callbacks' }
DebugSession >> wantsToBroweAndRecompileMethodNotFoundInStack: message [
	"call back method to avoid dependencies in debugger-model"
	"by default it returns false the modified code is not recompiled"
	
	^ false
]
