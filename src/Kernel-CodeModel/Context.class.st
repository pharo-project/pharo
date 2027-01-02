"
Instance variables:
	receiver: <Object> (self)
	closureOrNil: <BlockClosure|nil> 
		nil if I'm a method context
		the blockClosure being executed if I'm a block context
	method <CompiledMethod> 
		method being executed if I'm a method context
		method holding the block if I'm a block context
	variable fields: <Object> temporary variables (including arguments)

My instances hold all the dynamic state associated with the execution of either a method activation resulting from a message send or a block activation resulting from a block evaluation.
	
MethodContexts, though normal in their variable size, are actually only used in two sizes, small and large, which are determined by the temporary space required by the method being executed.

MethodContexts must only be created using the method newForMethod:.  Note that it is impossible to determine the real object size of a MethodContext except by asking for the frameSize of its method.  Any fields above the stack pointer (stackp) are truly invisible -- even (and especially!) to the garbage collector.  Any store into stackp other than by the primitive method stackp: is potentially fatal.
"
Class {
	#name : 'Context',
	#superclass : 'Object',
	#type : 'variable',
	#instVars : [
		'sender',
		'pc',
		'stackp',
		'method',
		'closureOrNil',
		'receiver'
	],
	#classVars : [
		'PrimitiveFailToken'
	],
	#category : 'Kernel-CodeModel-Methods',
	#package : 'Kernel-CodeModel',
	#tag : 'Methods'
}

{ #category : 'enumerating' }
Context class >> allInstances [
	"Answer all instances of the receiver."
	
	<primitive: 177>
	<reflection: 'Memory Scanning - Instances of a class'>
	"The primitive can fail because memory is low.  If so, fall back on the old
	 enumeration code, which gives the system a chance to GC and/or grow.
	 Because aBlock might change the class of inst (for example, using become:),
	 it is essential to compute next before aBlock value: inst.
	 Only count until thisContext since this context has been created only to
	 compute the existing instances."
	| inst insts next |
	insts := WriteStream on: (Array new: 64).
	inst := self someInstance.
	[inst == thisContext or: [inst == nil]] whileFalse:
		[next := inst nextInstance.
		 insts nextPut: inst.
		 inst := next].
	^insts contents
]

{ #category : 'hacks' }
Context class >> allInstancesDo: aBlock [
	"Evaluate aBlock with each of the current instances of the receiver."
	<reflection: 'Memory Scanning - Instances of a class'>
	| instances inst next |
	instances := self allInstancesOrNil.
	instances ifNotNil:
		[instances do: aBlock.
		 ^self].
	"allInstancesOrNil can fail because memory is low.  If so, fall back on the old
	 enumeration code.  Because aBlock might change the class of inst (for example,
	 using become:), it is essential to compute next before aBlock value: inst.
	 Only count until thisContext since evaluation of aBlock will create new contexts."
	inst := self someInstance.
	[inst == thisContext or: [inst == nil]] whileFalse:
		[next := inst nextInstance.
		 aBlock value: inst.
		 inst := next]
]

{ #category : 'instance creation' }
Context class >> basicNew: size [
	self error: 'Contexts must only be created with newForMethod:'
]

{ #category : 'private' }
Context class >> carefullyPrint: anObject on: aStream [
	aStream nextPutAll: ([anObject printString]
		on: Error
		do: ['unprintable ' , anObject class name])
]

{ #category : 'compiler' }
Context class >> compiler [
	"The JIT compiler needs to trap all reads to instance variables of contexts. As this check is costly, it is only done in the long form of the bytecodes, which are not used often. In this hierarchy we force the compiler to alwasy generate long bytecodes"
	^super compiler options: #(+ optionLongIvarAccessBytecodes)
]

{ #category : 'special context creation' }
Context class >> contextEnsure: block [
	"Create an #ensure: context that is ready to return from executing its receiver"

	| ctxt chain |
	ctxt := thisContext.
	[chain := thisContext sender.

		"As the jump will return to the current context inside the context ensure:
		It is needed to emulate the return value of sending the message ensure:
		If this is not done, the context will do an additional pop, affecting the temporary variables.
		This is required because we are breaking a condition on Context >> jump.
		The receiver of jump should be a Top context, in this case it is not. "
		ctxt push: nil.
		ctxt jump] ensure: block.
	"jump above will resume here without unwinding chain.
	Cut it only now: until the jump it is the stack of the active process, which would lose the rest
	of it if it was terminated by another process in between"
	chain cut: ctxt.
	^ chain
]

{ #category : 'special context creation' }
Context class >> contextOn: exceptionClass do: block [
	"Create an #on:do: context that is ready to return from executing its receiver"

	| ctxt chain |
	ctxt := thisContext.
	[chain := thisContext sender.

		"As the jump will return to the current context inside the context on:do:
		It is needed to emulate the return value of sending the message on:do:
		If this is not done, the context will do an additional pop, affecting the temporary variables.
		This is required because we are breaking a condition on Context >> jump.
		The receiver of jump should be a Top context, in this case it is not. "
		ctxt push:nil.
		ctxt jump] on: exceptionClass do: block.
	"jump above will resume here without unwinding chain.
	Cut it only now: until the jump it is the stack of the active process, which would lose the rest
	of it if it was terminated by another process in between"
	chain cut: ctxt.
	^ chain
]

{ #category : 'class initialization' }
Context class >> initialize [

	"A unique object to be returned when a primitive fails during simulation"
	PrimitiveFailToken := Object new
]

{ #category : 'instance creation' }
Context class >> new [

	self error: 'Contexts must only be created with newForMethod:'
]

{ #category : 'instance creation' }
Context class >> new: size [

	self error: 'Contexts must only be created with newForMethod:'
]

{ #category : 'instance creation' }
Context class >> newForMethod: aMethod [
	"This is the only method for creating new contexts, other than primitive cloning.
	Any other attempts, such as inherited methods like shallowCopy, should be
	avoided or must at least be rewritten to determine the proper size from the
	method being activated.  This is because asking a context its size (even basicSize!)
	will not return the real object size but only the number of fields currently
	accessible, as determined by stackp."

	^ super basicNew: aMethod frameSize
]

{ #category : 'simulation' }
Context class >> primitiveFailToken [

	^ self primitiveFailTokenFor: nil
]

{ #category : 'simulation' }
Context class >> primitiveFailTokenFor: errorCode [

	^ { PrimitiveFailToken. errorCode }
]

{ #category : 'instance creation' }
Context class >> sender: s receiver: r method: m arguments: args [
	"Answer an instance of me with attributes set to the arguments."

	^(self newForMethod: m) setSender: s receiver: r method: m arguments: args
]

{ #category : 'special context creation' }
Context class >> theReturnMethod [

	| meth |
	meth := self lookupSelector: #return:.
	meth isPrimitive ifTrue: [^ self error: 'expected #return: to not be a primitive'].
	^ meth
]

{ #category : 'private' }
Context >> aboutToReturn: result through: firstUnwindContext [

	"Called from VM when an unwindBlock is found between self and its home.
	 Return to home's sender, executing unwind blocks on the way."

	self home return: result through: firstUnwindContext
]

{ #category : 'controlling' }
Context >> activateMethod: newMethod withArgs: args receiver: rcvr class: class [
	"Answer a Context initialized with the arguments."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	^Context
		sender: self
		receiver: rcvr
		method: newMethod
		arguments: args
]

{ #category : 'accessing' }
Context >> activeHome [
	"If executing closure, search senders for the activation of the original
	 (outermost) method that (indirectly) created my closure (the closureHome).
	 If the closureHome is not found on the sender chain answer nil.
	This method does not use #home and thus works for any block without and outerContext"

	| homeMethod |
	self isBlockContext ifFalse: [^self].
	homeMethod := self homeMethod.
	^self findMethodContextSuchThat: [:ctxt | ctxt method == homeMethod]
]

{ #category : 'accessing' }
Context >> activeOuterContext [
	"If executing closure, search senders for the activation in which the receiver's
	 closure was created (the receiver's outerContext).  If the outerContext is not
	 found on the sender chain answer nil."
	<reflection: 'Stack Manipulation - Context'>
	| outerContext |
	self isBlockContext ifFalse: [^self].
	self sender ifNil: [^nil].
	outerContext := self outerContext.
	^self sender findContextSuchThat: [:ctxt | ctxt = outerContext]
]

{ #category : 'accessing' }
Context >> arguments [
	"returns the arguments of a message invocation"
	<reflection: 'Stack Manipulation - Context'>
	^(1 to: self numArgs) collect: [:i | self basicAt: i]
]

{ #category : 'closure support' }
Context >> asContext [

	^ self
]

{ #category : 'accessing' }
Context >> at: index [
	"Primitive. Assumes receiver is indexable. Answer the value of an
	 indexable element in the receiver. Fail if the argument index is not an
	 Integer or is out of bounds. Essential. See Object documentation
	 whatIsAPrimitive.  Override the default primitive to give latitude to
	 the VM in context management."
	<reflection: 'Stack Manipulation - Context'>
	<primitive: 210>
	index isInteger ifTrue:
		[self errorSubscriptBounds: index].
	index isNumber
		ifTrue: [^self at: index asInteger]
		ifFalse: [self errorNonIntegerIndex]
]

{ #category : 'accessing' }
Context >> at: index put: value [
	"Primitive. Assumes receiver is indexable. Answer the value of an
	 indexable element in the receiver. Fail if the argument index is not
	 an Integer or is out of bounds. Essential. See Object documentation
	 whatIsAPrimitive.  Override the default primitive to give latitude to
	 the VM in context management."

	<reflection: 'Stack Manipulation - Context'>
	<primitive: 211>
	index isInteger ifTrue:
		[self errorSubscriptBounds: index].
	index isNumber
		ifTrue: [^self at: index asInteger put: value]
		ifFalse: [self errorNonIntegerIndex]
]

{ #category : 'accessing' }
Context >> basicAt: index [
	"Primitive. Assumes receiver is indexable. Answer the value of an
	 indexable element in the receiver. Fail if the argument index is not an
	 Integer or is out of bounds. Essential. See Object documentation
	 whatIsAPrimitive.  Override the default primitive to give latitude to
	 the VM in context management."

	<primitive: 210>
	index isInteger ifTrue:
		[self errorSubscriptBounds: index].
	self errorNonIntegerIndex
]

{ #category : 'accessing' }
Context >> basicAt: index put: value [
	"Primitive. Assumes receiver is indexable. Answer the value of an
	 indexable element in the receiver. Fail if the argument index is not
	 an Integer or is out of bounds. Essential. See Object documentation
	 whatIsAPrimitive.  Override the default primitive to give latitude to
	 the VM in context management."

	<primitive: 211>
	index isInteger ifTrue:
		[self errorSubscriptBounds: index].
	self errorNonIntegerIndex
]

{ #category : 'accessing' }
Context >> basicSize [
	"Primitive. Answer the number of indexable variables in the receiver.
	This value is the same as the largest legal subscript. Essential. Do not
	override in any subclass. See Object documentation whatIsAPrimitive.  Override the default primitive to give latitude to
	 the VM in context management."
	<reflection: 'Class structural inspection - Instance variable inspection'>
	<primitive: 212>
	"The number of indexable fields of fixed-length objects is 0"
	^self primitiveFail
]

{ #category : 'testing' }
Context >> belongsToDoIt [
	^self homeMethod isDoIt
]

{ #category : 'queries' }
Context >> bottomContext [
	"Return the last context (the first context invoked) in my sender chain"

	^ self findContextSuchThat: [ :context | context sender isNil]
]

{ #category : 'private - exceptions' }
Context >> canHandleSignal: exception [
	"Sent to handler (on:do:) contexts only.  If my exception class (first arg) handles exception then return true, otherwise forward this message to the next handler context.  If none left, return false (see nil>>canHandleSignal:)"

	^ (self exceptionClass handles: exception)
		or: [ self nextHandlerContext canHandleSignal: exception ]
]

{ #category : 'private - exceptions' }
Context >> cannotReturn: result [
	"NB: Nil the receiver's pc to make sure it can't resume.
	Backup the pc before nilling for the sake of debugging.
	Example: 
	Without nilling the pc the following example would crash the VM after resumption:
	[[^ 1] on: BlockCannotReturn do: #resume ] fork
	and the following example would run and happily execute an illegal return after resumption:
	[[true ifTrue: [^ 1]] on: BlockCannotReturn do: #resume ] fork
	"

	closureOrNil ifNotNil: [ 
		BlockCannotReturn result: result from: self home.
		^self push: pc; pc: nil ].
	self error: 'computation has been terminated'
]

{ #category : 'private' }
Context >> cannotReturn: result to: aContext [
	"The receiver tried to return result to homeContext that no longer exists."

	^ ContextCannotReturn result: result to: aContext
]

{ #category : 'accessing' }
Context >> client [
	"Answer the client, that is, the object that sent the message that created this context."

	^sender receiver
]

{ #category : 'accessing' }
Context >> closure [
	^closureOrNil
]

{ #category : 'accessing' }
Context >> compiledCode [

	^method
]

{ #category : 'accessing' }
Context >> contextClass [
"The context class of a message send should be the one of the method to be evaluated, because if that method has some super sends, the method lookup won't work as expected'"

	^self compiledCode methodClass
]

{ #category : 'debugger access' }
Context >> contextStack [
	"Answer an Array of the contexts on the receiver's sender chain."

	^self stackOfSize: 100000
]

{ #category : 'closure support' }
Context >> contextTag [
	"Context tags may be used for referring to contexts instead of contexts themselves as they can be copied and will continue to work in other processes (continuations). By default, we use the context itself to as its tag."
	^self
]

{ #category : 'queries' }
Context >> copyStack [

	^ self copyTo: nil
]

{ #category : 'queries' }
Context >> copyTo: aContext [
	"Copy self and my sender chain down to, but not including, aContext.  End of copied chain will have nil sender."

	| copy |
	self == aContext ifTrue: [^ nil].
	copy := self copy.
	self sender ifNotNil: [
		copy privSender: (self sender copyTo: aContext)].
	^ copy
]

{ #category : 'accessing' }
Context >> currentPC [

	"we need to guard for dead contexts (pc is nil)"
	^ self isDead
		  ifTrue: [ self endPC ]
		  ifFalse: [ pc ]
]

{ #category : 'private' }
Context >> cut: aContext [
	"Cut aContext and its senders from my sender chain"

	| context callee |
	context := self.
	[ context == aContext ] whileFalse: [
		callee := context.
		context := context sender.
		context ifNil: [
			aContext ifNotNil: [
				self error: 'aContext not a sender' ]]].
	callee privSender: nil
]

{ #category : 'accessing' }
Context >> deadContextForClosure: closure [

	| outerMethod |
	outerMethod := closure literalAt: closure literals size + 1.

	^ (self class
		   sender: self
		   receiver: nil
		   method: outerMethod
		   arguments: {  })
		  pc: nil;
		  yourself
]

{ #category : 'debugger access' }
Context >> depthBelow: aContext [
	"Answer how many calls there are between this and aContext."

	| context depth |
	context := self.
	depth := 0.
	[ context == aContext or: [ context == nil ]]
		whileFalse: [
			context := context sender.
			depth := depth + 1 ].
	^ depth
]

{ #category : 'private' }
Context >> endPC [
	^ self compiledCode endPC
]

{ #category : 'private - exceptions' }
Context >> evaluateSignal: exception [
	"The following primitive is just a marker used to find the evaluation context.
	See MethodContext>>#isHandlerOrSignalingContext. "

	<primitive: 199>
	<debuggerCompleteToSender>
	| value |
	exception privHandlerContext: self contextTag.
	value := self exceptionHandlerBlock cull: exception.
	"return from self if not otherwise directed in handle block"
	self return: value
]

{ #category : 'special context access' }
Context >> exception [
	"signaling context (Context>>evaluateSignal:) only. Access the exception argument.
	Answer nil if the receiver is not a signaling context."

	(self isBlockContext not and: [ self selector == #evaluateSignal: ])
		ifFalse: [ ^ nil ].
	^ self tempAt: 1
]

{ #category : 'special context access' }
Context >> exceptionClass [
	"handlercontext only. access temporaries from BlockClosure>>#on:do:"
	^self tempAt: 1
]

{ #category : 'special context access' }
Context >> exceptionHandlerBlock [
	"handlercontext only. access temporaries from BlockClosure>>#on:do:"
	^self tempAt: 2
]

{ #category : 'private - exceptions' }
Context >> exceptionsToCaptureWhenStepping [

	| exceptionsToCapture exceptionsSet |
	exceptionsToCapture := Exception allSubclasses select: [ :c |
		                       c captureIfSignalledWhenStepping ].
	exceptionsSet := ExceptionSet new.
	exceptionsToCapture do: [ :e | exceptionsSet add: e ].
	^ exceptionsSet
]

{ #category : 'accessing' }
Context >> executedPC [

	"Return the PC of the previous instruction.
	Heuristic (maybe wrong) we just go back one byte"
	^ self currentPC - 1 max: method initialPC
]

{ #category : 'debugger access' }
Context >> filterDebuggerStack [
	"Answer self or the first sender that do not have the pragma `debuggerCompleteToSender` or belong to the `Exception` class hierarchy"

	^ ((self method methodClass instanceSide includesBehavior: Exception)
		   or: [ self method hasPragmaNamed: #debuggerCompleteToSender ])
		  ifTrue: [ sender ifNotNil: [ sender filterDebuggerStack ] ]
		  ifFalse: [ self ]
]

{ #category : 'queries' }
Context >> findContextSuchThat: testBlock [
	"Search self and my sender chain for first one that satisfies testBlock.  Return nil if none satisfy"

	| context |
	context := self.
	[ context isNil ] whileFalse: [
		(testBlock value: context)
			ifTrue: [ ^ context ].
		context := context sender ].
	^ nil
]

{ #category : 'queries' }
Context >> findMethodContextSuchThat: testBlock [
	"Search self and my sender chain for first one that satisfies testBlock. Ignore block contexts. Return nil if none satisfy"

	| context |
	context := self.
	[ context isNil ] whileFalse: [
		(context isBlockContext not and: [testBlock value: context])
			ifTrue: [ ^ context ].
		context := context sender ].
	^ nil
]

{ #category : 'private - exceptions' }
Context >> findNextHandlerContext [
	"Return the next handler marked context, returning nil if there is none.
	Search starts with self and proceeds up to nil."
	| context searchStartContext |
	context := self findNextHandlerOrSignalingContext.
	context ifNil: [ ^ nil ].
	context isHandlerContext ifTrue: [ ^ context ].
	"If it isn't a handler context, it must be a signaling context.
	When we reach a signaling context we must skip over any handlers
	that might be on the stack between the signaling context and the handler context for that signal"
	searchStartContext := context exception privHandlerContext ifNil: [ context ].
	^searchStartContext nextHandlerContext
]

{ #category : 'private - exceptions' }
Context >> findNextHandlerOrSignalingContext [
	"Return the next handler/signaling marked context, answering nil if there is none.
	Search starts with self and proceeds up to nil."

	<primitive: 197>
	| context |
	context := self.
	[
	context isHandlerOrSignalingContext
		ifTrue: [ ^ context ].
	(context := context sender) == nil ] whileFalse.
	^ nil
]

{ #category : 'private - exceptions' }
Context >> findNextUnwindContextUpTo: aContext [
	"Return the next unwind marked above the receiver, returning nil if there is none.  Search proceeds up to but not including aContext."

	| context |
	<primitive: 195>
	context := self.
	[
		(context := context sender) == nil
		or: [ context == aContext ]
	] whileFalse: [
		context isUnwindContext
			ifTrue: [ ^context ]].
	^nil
]

{ #category : 'private - exceptions' }
Context >> handleSignal: exception [
	"Sent to handler (on:do:) contexts only.  If my exception class (first arg) handles exception then execute my handle block (second arg), otherwise forward this message to the next handler context.  If none left, execute exception's defaultAction (see nil>>handleSignal:)."
	<debuggerCompleteToSender>
	(self exceptionClass handles: exception)
		ifFalse: [ ^ self nextHandlerContext handleSignal: exception ].
	self evaluateSignal: exception
]

{ #category : 'testing' }
Context >> hasContext: aContext [
	"Answer whether aContext is me or one of my senders"

	^ (self findContextSuchThat: [ :context | context == aContext ]) isNotNil
]

{ #category : 'testing' }
Context >> hasNonLocalReturn [
	"check if this context does a non-local return, do not recurse into nested blocks as they will have anohter context"
	^ closureOrNil
		  ifNil: [ false ]
		  ifNotNil: [ :closure | closure compiledBlock hasMethodReturn ]
]

{ #category : 'testing' }
Context >> hasSender: context [
	"Answer whether the receiver is strictly above context on the stack."

	| senderContext |
	self == context
		ifTrue: [^false].
	senderContext := sender.
	[senderContext == nil]
		whileFalse: [
			senderContext == context
				ifTrue: [^true].
			senderContext := senderContext sender].
	^false
]

{ #category : 'accessing' }
Context >> home [
	"Answer the context in which the receiver was defined, i.e. the context from which an ^-return ] should return from."

	closureOrNil ifNil: [ ^ self ].
	"this happens for clean blocks, we try to find the home on the stack"
	^ closureOrNil outerContext
		  ifNil: [ self activeHome ifNil: [ self deadContextForClosure: self method ] ]
		  ifNotNil: [ :outer | outer home ]
]

{ #category : 'accessing' }
Context >> homeMethod [
	"Answer the method in which the receiver was defined, i.e. the context from which an ^-return ] should return from. Note: implemented to not need #home"

	^ closureOrNil ifNil: [ self method ] ifNotNil: [ :closure | closure homeMethod ]
]

{ #category : 'private' }
Context >> insertSender: aContext [
	"Insert aContext and its sender chain between me and my sender.  Return new callee of my original sender."

	| context |
	context := aContext bottomContext.
	context privSender: self sender.
	self privSender: aContext.
	^ context
]

{ #category : 'private' }
Context >> instVarAt: index put: value [
	<reflection: 'Stack Manipulation - Context'>
	index = 3
		ifTrue: [
			self stackp: value.
			^ value].
	^ super instVarAt: index put: value
]

{ #category : 'testing' }
Context >> isBlockContext [
	"Is this executing a block versus a method?  In the new closure
	 implemetation this is true if closureOrNil is not nil, in which case
	 it should be holding a BlockClosure."

	^closureOrNil isClosure
]

{ #category : 'testing' }
Context >> isBottomContext [
	"Answer if this is the last context (the first context invoked) in my sender chain"

	^sender isNil
]

{ #category : 'testing' }
Context >> isContext [
	^true
]

{ #category : 'testing' }
Context >> isDead [

	^ pc isNil
]

{ #category : 'testing' }
Context >> isEndOfProcessTermination [
	"The normal completion of any process always ends at Process>>doTerminationFromYourself method
	(see #newProcess and #terminateRealActive).
	The last instruction is the call to #suspend primitive method
	which finally removes the process from the scheduler.
	This precise criteria of the terminated process is used here"
	method selector == #doTerminationFromYourself ifFalse: [ ^false ].
	method methodClass == Process ifFalse: [ ^false ].
	^pc = (self endPC - 1)
]

{ #category : 'testing' }
Context >> isExecutingBlock [
	"for compatibility"
	^self isBlockContext
]

{ #category : 'private' }
Context >> isFailToken: anObject [
	^ (self objectClass: anObject) == Array
			and: [ anObject size = 2 and: [(anObject at: 1) == PrimitiveFailToken]]
]

{ #category : 'private - exceptions' }
Context >> isHandlerContext [
	"is this context for #on:do:?"
	^self isHandlerOrSignalingContext and: [ self selector == #on:do: ]
]

{ #category : 'private - exceptions' }
Context >> isHandlerOrSignalingContext [
	"Both BlockClosure>>on:do: (handler) and Context>>evaluateSignal: (signaling)
	are marked with primitive 199."
	^method primitive = 199
]

{ #category : 'private' }
Context >> isPrimFailToken: anObject [
	^ (self objectClass: anObject) == Array
		  and: [anObject size = 2
		  and: [anObject first == PrimitiveFailToken]]
]

{ #category : 'private - exceptions' }
Context >> isUnwindContext [
	"is this context for  method that is marked?"
	^method primitive = 198
]

{ #category : 'controlling' }
Context >> jump [
	"Abandon thisContext and resume self instead (using the same current process).  You may want to save thisContext's sender before calling this so you can jump back to it.
	Self MUST BE a top context (ie. a suspended context or an abandoned context that was jumped out of).  A top context already has its return value on its stack (see Interpreter>>primitiveSuspend and other suspending primitives).
	If self is not a top context is the responsibility of the caller to push something in the context. If this is not guarantee an error when accessing the values in the context is produced. Pay special attention to the implementation of Context class >> #contextOn: exceptionClass do: block and Context class >> #contextEnsure:.

	thisContext's sender is converted to a top context (by pushing a nil return value on its stack) so it can be jump back to."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| top |
	"Make abandoned context a top context (has return value (nil)) so it can be jumped back to"
	thisContext sender push: nil.

	"Pop self return value then return it to self (since we jump to self by returning to it)"
	stackp = 0 ifTrue: [self stepUntilSomethingOnStack].
	stackp = 0 ifTrue: [self push: nil].  "must be quick return self/constant"
	top := self pop.
	thisContext privSender: self.
	^ top
]

{ #category : 'accessing' }
Context >> method [
	"self
		deprecated: 'Should use compiledCode since it can be CompiledMethod or a CompiledBlock'
		transformWith: '`@receiver method'
						-> '`@receiver compiledCode'."
	<reflection: 'Stack Manipulation - Context'>
	^method
]

{ #category : 'debugger access' }
Context >> methodClass [
	"Answer the class in which the receiver's method was found."

	^self compiledCode methodClass ifNil:[self receiver class]
]

{ #category : 'accessing' }
Context >> methodNode [
	^ self homeMethod methodNode
]

{ #category : 'private - exceptions' }
Context >> nextHandlerContext [

	^ self sender findNextHandlerContext
]

{ #category : 'accessing' }
Context >> numArgs [
	"Answer the number of arguments for this activation."
	<reflection: 'Stack Manipulation - Context'>
	^closureOrNil
		ifNil: [method numArgs]
		ifNotNil: [closureOrNil numArgs]
]

{ #category : 'accessing' }
Context >> numTemps [
	"Answer the number of temporaries for this activation; this includes
	 the number of arguments, and for blocks, the number of copied values."
	^closureOrNil
		ifNil: [method numTemps]
		ifNotNil: [closureOrNil numTemps]
]

{ #category : 'mirror primitives' }
Context >> object: anObject basicAt: index [
	"Answer the value of an indexable element in the argument anObject without sending
	 it a message. Fail if the argument index is not an Integer or is out of bounds, or if
	 anObject is not indexable. This mimics the action of the VM when it indexes an object.
	 Used to simulate the execution machinery by, for example, the debugger.
	 Primitive.  See Object documentation whatIsAPrimitive."
	<reflection: 'Object Inspection - State inspection'>
	<primitive: 60>
	index isInteger ifTrue: [self errorSubscriptBounds: index].
	index isNumber
		ifTrue: [^self object: anObject basicAt: index asInteger]
		ifFalse: [self errorNonIntegerIndex]
]

{ #category : 'mirror primitives' }
Context >> object: anObject basicAt: index put: value [
	"Store the last argument
	 value in the indexable element of the argument anObject indicated by index without sending
	 anObject a message. Fail if the argument index is not an Integer or is out of bounds, or if
	 anObject is not indexable, or if value is an inappropriate value for anObject's indexable slots.
	 This mimics the action of the VM when it indexes an object.
	 Used to simulate the execution machinery by, for example, the debugger.
	 Primitive.  See Object documentation whatIsAPrimitive."
	<reflection: 'Object Modification - State modification'>
	<primitive: 61>
	index isInteger
		ifTrue: [(index >= 1 and: [index <= (self objectSize: anObject)])
					ifFalse: [self errorSubscriptBounds: index]].
	index isNumber
		ifTrue: [^self object: anObject basicAt: index asInteger put: value]
		ifFalse: [self errorNonIntegerIndex].
	anObject isReadOnlyObject
		ifTrue: [ ^ (ModificationForbidden new
				object: anObject;
				fieldIndex: index;
				newValue: value;
				retrySelector: #basicAt:put:) signal ].
	self errorImproperStore
]

{ #category : 'mirror primitives' }
Context >> object: anObject eqeq: anOtherObject [
	"Answer whether the first and second arguments are the same object (have the
	 same object pointer) without sending a message to the first argument.  This
	 mimics the action of the VM when it compares two object pointers.  Used to
	 simulate the execution machinery by, for example, the debugger.
	 Primitive.  See Object documentation whatIsAPrimitive."
	<reflection: 'Object Inspection - Accessing object identity'>
	<primitive: 110>
	self primitiveFailed
]

{ #category : 'mirror primitives' }
Context >> object: anObject instVarAt: anIndex [
	"Primitive. Answer a fixed variable in an object. The numbering of the
	 variables corresponds to the named instance variables. Fail if the index
	 is not an Integer or is not the index of a fixed variable. Essential for the
	 debugger. See  Object documentation whatIsAPrimitive."
	<reflection: 'Object Inspection - State inspection'>
	<primitive: 73>
	"Access beyond fixed variables."
	^self object: anObject basicAt: anIndex - (self objectClass: anObject) instSize
]

{ #category : 'mirror primitives' }
Context >> object: anObject instVarAt: anIndex put: aValue [
	"Primitive. Store a value into a fixed variable in the argument anObject.
	 The numbering of the variables corresponds to the named instance
	 variables.  Fail if the index is not an Integer or is not the index of a
	 fixed variable.  Answer the value stored as the result. Using this
	 message violates the  principle that each object has sovereign control
	 over the storing of values into its instance variables. Essential for the
	 debugger. See Object documentation whatIsAPrimitive."
	<reflection: 'Object Modification - State modification'>
	<primitive: 74>
	"Access beyond fixed fields"
	^self object: anObject basicAt: anIndex - (self objectClass: anObject) instSize put: aValue
]

{ #category : 'mirror primitives' }
Context >> object: anObject perform: selector withArguments: argArray inClass: lookupClass [
	"Send the selector, aSymbol, to anObject with arguments in argArray.
	 Fail if the number of arguments expected by the selector
	 does not match the size of argArray, or if lookupClass
	 cannot be found among the anObject's superclasses.
	 Primitive. Essential for the debugger."
	<reflection: 'Message sending and code execution - Arbitrary method/primitive execution'>
	<primitive: 100 error: error>
	selector isSymbol
		ifFalse: [ ^ self error: 'selector argument must be a Symbol' ].
	(argArray isMemberOf: Array)
		ifFalse: [ ^ self error: 'argArray must be an Array' ].
	selector numArgs = argArray size
		ifFalse: [ ^ self error: 'incorrect number of arguments' ].
	((self objectClass: anObject) includesBehavior: lookupClass)
		ifFalse: [ ^ self error: 'lookupClass is not in anObject''s inheritance chain' ].
	self primitiveFailed
]

{ #category : 'mirror primitives' }
Context >> objectClass: aReceiver [
	<reflection: 'Object Inspection - Accessing object class'>
	<primitive: 111>
	self primitiveFailed
]

{ #category : 'mirror primitives' }
Context >> objectSize: anObject [
	"Answer the number of indexable variables in the argument anObject without sending
	 it a message. This mimics the action of the VM when it fetches an object's variable size.
	 Used to simulate the execution machinery by, for example, the debugger.
	 Primitive.  See Object documentation whatIsAPrimitive."
	<reflection: 'Object Inspection - State inspection'>
	<primitive: 62>
	"The number of indexable fields of fixed-length objects is 0"
	^0
]

{ #category : 'accessing' }
Context >> outerContext [
	"Answer the context within which the receiver is nested."

	<reflection: 'Stack Manipulation - Context'>
	^ closureOrNil ifNotNil: [ closureOrNil outerContext ]
]

{ #category : 'accessing' }
Context >> pc [
	^ pc
]

{ #category : 'accessing' }
Context >> pc: anInteger [
	pc := anInteger
]

{ #category : 'controlling' }
Context >> pop [
	"Answer the top of the receiver's stack and remove the top of the stack."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| value |
	value := self at: stackp.
	self stackp: stackp - 1.
	^ value
]

{ #category : 'printing' }
Context >> printOn: aStream [

	"Print this single context in the form:
	  ReceiverClass (ClassOwnerOfTheMethod) >> methodSelector
	
	special cases:
		- ClassOwnerOfTheMethod is optional if ClassOwnerOfTheMethod == ReceiverClass
		- in case of a DNU, we use as methodSelector: #doesNotUnderstand: #selectorNotUnderstood
		- in case of a block, prefix it with '[ ] in: '
	"
	
	| selector class mclass |
	
	closureOrNil ifNotNil: [ aStream nextPutAll: '[ ] in '	 ].

	"If this is a context without compiled code, it is very potentially broken.
	Just fall back to a simple print"
	self compiledCode ifNil: [ ^ super printOn: aStream ].

	"Print the receiver's class"
	class := self receiver class.
	aStream nextPutAll: class name.
	
	"Now the class where the method is installed, if necessary"
	mclass := self methodClass.
	mclass == class ifFalse: [
			aStream nextPut: $(.
			aStream nextPutAll: mclass name.
			aStream nextPut: $) ].

	"And the selector"
	aStream nextPutAll: '>>'.
	selector := self selector.
	aStream nextPutAll: selector asString.

	"Handle #doesNotUnderstand:"
	selector = #doesNotUnderstand: ifFalse: [ ^ self ].
	aStream space.
	(self tempAt: 1) selector asString printOn: aStream
]

{ #category : 'printing' }
Context >> printStackTraceOn: aStream [
	"Print the stack trace starting from this context up to the bottom of the stack"

	self withSendersDo: [ :context |
			context printOn: aStream.
			aStream newLine ]
]

{ #category : 'initialization' }
Context >> privRefresh [
	"Reinitialize the receiver so that it is in the state it was at its creation."
	 closureOrNil
		ifNotNil:
			[pc := closureOrNil startpc.
			self stackp: closureOrNil initialStackPointer.
			1 to: closureOrNil numCopiedValues do:
				[:i | self tempAt: closureOrNil numArgs + i put: (closureOrNil at: i)].
			closureOrNil clearTemporariesOn: self]
		ifNil:
			[pc := method initialPC.
			self stackp: method numTemps.
			method numArgs+1 to: method numTemps do:
				[:i | self tempAt: i put: nil]]
]

{ #category : 'initialization' }
Context >> privRefreshWith: aCompiledMethod [
	"Reinitialize the receiver as though it had been for a different method.
	 Used by a Debugger when one of the methods to which it refers is
	 recompiled."

	aCompiledMethod isCompiledMethod ifFalse:
		[self error: 'method can only be set to aCompiledMethod'].
	method := aCompiledMethod.
	[closureOrNil == nil] assert.
	"was: receiverMap := nil."
	self privRefresh
]

{ #category : 'private' }
Context >> privSender: aContext [

	sender := aContext
]

{ #category : 'controlling' }
Context >> push: value [
	"Push value on the receiver's stack."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	self stackp: stackp + 1.
	self at: stackp put: value
]

{ #category : 'system simulation' }
Context >> pushArgs: arguments from: senderContext [
	"Helps simulate action of the value primitive for closures.
	 This is used by Context>>runSimulated:contextAtEachStep:"

	closureOrNil
		ifNil: [self error: 'context needs a closure!']
		ifNotNil: [
			"See BlockClosure>>asContextWithSender:"
			 stackp ~= (closureOrNil numArgs + closureOrNil numCopiedValues)
				ifTrue: [ self error: 'stack pointer is incorrect!' ]].

	1 to: closureOrNil numArgs do: [:i |
		self at: i put: (arguments at: i)].
	sender := senderContext
]

{ #category : 'private' }
Context >> quickMethodPrimitiveBytecodeSize [

	"A quick method starts with a 3 bytecodes primitive (264 or 256)"

	^ 3
]

{ #category : 'accessing' }
Context >> receiver [
	<reflection: 'Stack Manipulation - Context'>
	^receiver
]

{ #category : 'private - exceptions' }
Context >> receiver: anObject [
	<reflection: 'Stack Manipulation - Context'>
	receiver := anObject
]

{ #category : 'debugger access' }
Context >> release [
	"Remove information from the receiver and all of the contexts on its
	sender chain in order to break circularities."

	self releaseTo: nil
]

{ #category : 'debugger access' }
Context >> releaseTo: caller [
	"Remove information from the receiver and the contexts on its sender
	chain up to caller in order to break circularities."

	| contex senderContext |
	contex := self.
	[ contex == nil or: [ contex == caller ]]
		whileFalse: [
			senderContext := contex sender.
			contex singleRelease.
			contex := senderContext ]
]

{ #category : 'accessing' }
Context >> removeSelf [
	"Nil the receiver pointer and answer its former value."

	| tempSelf |
	tempSelf := receiver.
	receiver := nil.
	^tempSelf
]

{ #category : 'controlling' }
Context >> resume [
	"Roll back thisContext to self and resume.  Execute unwind blocks when rolling back.  ASSUMES self is a sender of thisContext"
	<reflection: 'Stack Manipulation - Controlling the stack'>
	self resume: nil
]

{ #category : 'controlling' }
Context >> resume: value [
	"Unwind thisContext to self and resume with value as result of last send.  Execute unwind blocks when unwinding.  ASSUMES self is a sender of thisContext"
	<reflection: 'Stack Manipulation - Controlling the stack'>

	self resume: value through: (thisContext findNextUnwindContextUpTo: self)
]

{ #category : 'controlling' }
Context >> resume: value through: firstUnwindContext [
	"Unwind thisContext to self and resume with value as result of last send.
	 Execute any unwind blocks while unwinding.
	 ASSUMES self is a sender of thisContext."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| context unwindBlock |
	self isDead
		ifTrue: [ self cannotReturn: value to: self ].
	"note: nil value of firstUnwindContext is sent by #return:from: to invoke fresh search for first unwind context"
	context := firstUnwindContext ifNil: [thisContext findNextUnwindContextUpTo: self].
	[ context isNil ] whileFalse: [
		context unwindComplete ifNil:[
			context unwindComplete: true.
			unwindBlock := context unwindBlock.
			thisContext terminateTo: context.
			unwindBlock value].
		context := context findNextUnwindContextUpTo: self].
	thisContext terminateTo: self.
	^value
]

{ #category : 'controlling' }
Context >> resumeEvaluating: aBlock [
	"Unwind thisContext to self and resume with aBlock value as result of last send.
	Execute unwind blocks when unwinding.
	ASSUMES self is a sender of thisContext"
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| context unwindBlock |
	self isDead ifTrue: [self cannotReturn: aBlock value to: self].
	context := thisContext.
	[
		context := context findNextUnwindContextUpTo: self.
		context isNil
	] whileFalse: [
		context unwindComplete ifNil:[
			context unwindComplete: true.
			unwindBlock := context unwindBlock.
			thisContext terminateTo: context.
			unwindBlock value]
	].
	thisContext terminateTo: self.
	^aBlock value
]

{ #category : 'controlling' }
Context >> return [
	"Unwind until my sender is on top"
	<reflection: 'Stack Manipulation - Context'>
	self return: self receiver
]

{ #category : 'controlling' }
Context >> return: value [
	"Unwind thisContext to self and return value to self's sender.  Execute any unwind blocks while unwinding.  ASSUMES self is a sender of thisContext"
	<reflection: 'Stack Manipulation - Controlling the stack'>
	sender ifNil: [^self cannotReturn: value to: sender].
	sender resume: value
]

{ #category : 'controlling' }
Context >> return: value from: aSender [
	"For simulation.  Roll back self to aSender and return value from it.  Execute any unwind blocks on the way.  ASSUMES aSender is a sender of self"
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| newTop context |
	newTop := aSender sender.
	(aSender isDead or: [newTop isNil or: [newTop isDead]]) ifTrue:
		[^self pc: nil; send: #cannotReturn: to: self with: {value} super: false ].
	context := self findNextUnwindContextUpTo: newTop.
	(context isNotNil and: [ context unwindBlock = closureOrNil ]) ifTrue: [
		"Here the return happens inside the unwind block like in following example:
				[ #test ] ensure: [ ^ #returnFromUnwindBlock ]
		In such cases #findNextUnwindContextUpTo: returns the corresponding #ensure context
		because it is always a sender of unwind block.
		Here we detect this case and lookup the next unwind context after the current ensure section (current unwind)"
		context := context findNextUnwindContextUpTo: newTop ].
	context ifNotNil: [
			"note: nil is sent to #resume:through via #aboutToReturn:through: to invoke fresh search for next unwind context there"
		^ self send: #aboutToReturn:through: to: self with: {value. nil} super: false ].
	self releaseTo: newTop.
	newTop ifNotNil: [ newTop push: value ].
	^ newTop
]

{ #category : 'controlling' }
Context >> return: value through: firstUnwindContext [
	"Unwind thisContext to self and return value to self's sender.
	 Execute any unwind blocks while unwinding.
	 ASSUMES self is a sender of thisContext."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	sender ifNil: [self cannotReturn: value to: sender].
	sender resume: value through: firstUnwindContext
]

{ #category : 'controlling' }
Context >> runUntilErrorOrReturnFrom: aSender [
	"ASSUMES aSender is a sender of self.  Execute self's stack until aSender returns or an unhandled exception is raised.  Return a pair containing the new top context and a possibly nil exception.  The exception is not nil if it was raised before aSender returned and it was not handled.  The exception is returned rather than openning the debugger, giving the caller the choice of how to handle it."
	"Self is run by jumping directly to it (the active process abandons thisContext and executes self).  However, before jumping to self we insert an ensure block under aSender that jumps back to thisContext when evaluated.  We also insert an exception handler under aSender that jumps back to thisContext when an unhandled exception is raised.  In either case, the inserted ensure and exception handler are removed once control jumps back to thisContext."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| error context here topContext |
	here := thisContext.

	"Insert ensure and exception handler contexts under aSender"
	error := nil.
	context := aSender insertSender: (Context
		contextOn: self exceptionsToCaptureWhenStepping do: [:ex |
			error ifNil: [
				error := ex.
				topContext := thisContext.
				ex resumeUnchecked: here jump ]
			ifNotNil: [ ex pass ]]).
	context := context insertSender: (Context
		contextEnsure: [error ifNil: [
				topContext := thisContext.
				here jump]
		]).
	self jump.  "Control jumps to self"

	"Control resumes here once above ensure block or exception handler is executed"
	^ error ifNil: [
		"No error was raised, remove ensure context by stepping until popped"
		[ context isDead or: [ topContext isNil  ]] whileFalse: [topContext := topContext stepToCalleeOrNil].
		{topContext. nil}

	] ifNotNil: [
		"Error was raised, remove inserted above contexts then return signaler context"
		aSender terminateTo: context sender.  "remove above ensure and handler contexts"
		{topContext. error}
	]
]

{ #category : 'private' }
Context >> runUntilReturnFrom: aContext [
	"Run the receiver (which must be its stack top context) until aContext returns. Avoid a context that cannot return.
	Note: to avoid infinite recursion of MNU error inside unwind blocks, implement e.g. a wrapper around the message
	sentTo: receiver in #doesNotUnderstand:. Note: This method is a trivialized version of #runUntilErrorOrReturnFrom:
	and was intended to be used by #unwindTo as a helper method to unwind non-local returns inside unwind blocks."

	| here unwindBottom newTop |
	"Avoid a context that cannot return between self and aContext (see Note 1 below)"
	unwindBottom := self findContextSuchThat: [:ctx | ctx == aContext or: [ctx selector = #cannotReturn:]].
	newTop := unwindBottom sender.
	"Insert ensure context under unwindBottom in self's stack (see Note 2 below)"
	unwindBottom insertSender: (Context contextEnsure: [
		"here is nil if an exception unwinds the active process while creating this ensure context"
		here ifNotNil: [ here jump ] ]).
	here := thisContext.
	self jump.  "Control jumps to self (see Note 2 below)"
	"Control resumes here once the above inserted ensure block is executed"
	^newTop   "Return the new top context (see Note 3 below)"

	"Note 1: returning from #cannotReturn's sender would crash the VM so we install a guard ensure context right above it and after returning to #terminate the unwind will continue safely. Try running and debugging this example (avoid Proceeding the BCR error though; it would indeed crash the image):
	[[[] ensure: [^2]] ensure: [^42]] fork"
	"Note 2: self is run by jumping directly to it (the active process abandons thisContext and executes self on aProcess's stack; self is its top context). However, before jumping to self we insert an ensure block under unwindBottom context that jumps back to thisContext when evaluated. The inserted guard ensure context is removed once control jumps back to thisContext."
	"Note 3: it doesn't matter newTop is not a proper stack top context because #terminate will use it only as a starting point in the search for the next unwind context and the computation will never return here. Cf. the pattern in #runUntilErrorOrReturnFrom:: removing the inserted ensure context by stepping until popped when executing non-local returns is not applicable here and would fail the tests testTerminationDuringNestedUnwindWithReturn1 and 2."
]

{ #category : 'debugger access' }
Context >> selector [
	"Answer the selector of the method that created the receiver."
	<reflection: 'Stack Manipulation - Context'>
	^self compiledCode selector ifNil: [self compiledCode defaultSelector]
]

{ #category : 'controlling' }
Context >> send: selector super: superFlag numArgs: numArgs [
	"Simulate the action of bytecodes that send a message with selector, 
	selector. The argument, superFlag, tells whether the receiver of the 
	message was specified with 'super' in the source method. The arguments 
	of the message are found in the top numArgs locations on the stack and 
	the receiver just below them."

	| currentReceiver arguments  |
	arguments := Array new: numArgs.
	numArgs to: 1 by: -1 do: [ :i | 
		arguments at: i put: self pop ].
	currentReceiver := self pop.
"	selector == #doPrimitive:method:receiver:args:
		ifTrue: [answer := receiver 
					doPrimitive: (arguments at: 1)
					method: (arguments at: 2)
					receiver: (arguments at: 3)
					args: (arguments at: 4).
				self push: answer.
				^self]. "
	^ self send: selector to: currentReceiver with: arguments super: superFlag
]

{ #category : 'controlling' }
Context >> send: selector to: aReceiver with: arguments super: superFlag [

	"Simulate the action of sending a message with selector, selector, and
	arguments, args, to receiver. The argument, superFlag, tells whether the
	receiver of the message was specified with 'super' in the source method."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| class aMethod value context |
	class := superFlag
		         ifTrue: [
			         (self compiledCode literalAt:
				          self compiledCode numLiterals) value superclass ]
		         ifFalse: [ self objectClass: aReceiver ].
	aMethod := class lookupSelector: selector.
	aMethod == nil ifTrue: [
		^ self
			  send: #doesNotUnderstand:
			  to: aReceiver
			  with:
			  (Array with: (Message selector: selector arguments: arguments))
			  super: superFlag ].
	aMethod isCompiledMethod ifFalse: [
		^ self
			  send: #run:with:in:
			  to: aMethod
			  with: (Array with: selector with: arguments with: aReceiver)
			  super: superFlag ].

	(aMethod isRealPrimitive or:[ self compiledCode stepIntoQuickMethods not ]) ifTrue: [
		value := self
			         tryPrimitiveFor: aMethod
			         receiver: aReceiver
			         args: arguments.
		"primitive runs without failure?"
		(self isFailToken: value) ifFalse: [ ^ value ] ].

	(selector == #doesNotUnderstand: and: [
		 (class canUnderstand: #doesNotUnderstand:) not ]) ifTrue: [
		^ self error:
			  'Simulated message ' , (arguments at: 1) selector
			  , ' not understood' ].

	(selector == #terminateRealActive and: [ aReceiver == Processor ]) ifTrue: [
		"We should never simulate #terminateRealActive as it will terminate a simulating process
		(UI process of debugger) instead of the actual process under simulation.
		Therefore the simulation always delegates this method to the public one
		which explicitly supports the simulation with effective process logic.
		Notice that #terminateRealActive is a process completion method
		and normally users do not step over it"
		^self send: #terminateActive to: aReceiver with: arguments super: superFlag
	].

	"failure.. lets activate the method"
	context := self
		           activateMethod: aMethod
		           withArgs: arguments
		           receiver: aReceiver
		           class: class.

	"The quick method contains 3 bytecodes:
	- primitive 264 or 256: a 3 bytecode primitive (initialPC)
	- a push of a value (endPC - 1)
	- the return top instruction (endPC)
	When activating the quick method, we arrive on the PC corresponding to the primitive which is not suposed to be stepped.
	We have to fix the PC so that the next executed bytecode is the push.
	We do that by setting the PC to aMethod initialPC + 3 (the number of bytes of the primitive)."
	(aMethod isQuick and:[ self compiledCode stepIntoQuickMethods ]) ifTrue: [ context pc: aMethod initialPC + self quickMethodPrimitiveBytecodeSize].

	"check if activated method handles the error code (a first bytecode will be store into temp)"
	"long store temp"
	(context compiledCode at: context pc) = 129 ifTrue: [
		context at: context stackPtr put: value last ].
	^ context
]

{ #category : 'debugger access' }
Context >> sender [
	"Answer the context that sent the message that created the receiver."
	<reflection: 'Stack Manipulation - Context'>
	^sender
]

{ #category : 'debugger access' }
Context >> sender: aContext [

	sender := aContext
]

{ #category : 'private' }
Context >> setNamedPrimitiveInformationFrom: fromMethod toMethod: toMethod [
	"For named primitives, the first literal contains a special object that has information of the primitive. In this method we cope such information from one to another one."
	| spec |
	spec := toMethod literalAt: 1.
	spec replaceFrom: 1 to: spec size with: (fromMethod literalAt: 1) startingAt: 1
]

{ #category : 'private' }
Context >> setSender: newSender receiver: newReceiver method: newMethod arguments: arguments [
	"Create the receiver's initial state."

	sender := newSender.
	receiver := newReceiver.
	method := newMethod.
	closureOrNil := nil.
	pc := method initialPC.
	self stackp: method numTemps.
	1 to: arguments size do: [ :i |
		self at: i put: (arguments at: i)]
]

{ #category : 'private' }
Context >> setSender: newSender receiver: newReceiver method: newMethod closure: newClosure startpc: startpc [
	"Create the receiver's initial state."

	sender := newSender.
	receiver := newReceiver.
	method := newMethod.
	closureOrNil := newClosure.
	pc := startpc.
	stackp := 0
]

{ #category : 'debugger access' }
Context >> singleRelease [
	"Remove information from the receiver in order to break circularities."

	stackp ifNotNil: [
		1 to: stackp do: [ :i |
			self at: i put: nil ]].
	sender := nil.
	pc := nil
]

{ #category : 'accessing' }
Context >> size [
	"Primitive. Answer the number of indexable variables in the receiver.
	This value is the same as the largest legal subscript. Essential. See Object
	documentation whatIsAPrimitive.  Override the default primitive to give latitude to
	 the VM in context management."

	<primitive: 212>
	"The number of indexable fields of fixed-length objects is 0"
	^self primitiveFail
]

{ #category : 'debugger access' }
Context >> sourceCode [
	^self compiledCode sourceCode
]

{ #category : 'debugger access' }
Context >> stack [
	"Answer an Array of the contexts on the receiver's sender chain."

	^self stackOfSize: 9999
]

{ #category : 'debugger access' }
Context >> stackOfSize: limit [
	"Answer an OrderedCollection of the top 'limit' contexts
	 on the receiver's sender chain."

	| stack context |
	stack := OrderedCollection new.
	stack addLast: (context := self).
	[(context := context sender) ~~ nil
	 and: [stack size < limit]] whileTrue: [
		stack addLast: context ].
	^ stack
]

{ #category : 'accessing' }
Context >> stackOverflow [

	self error: 'Stack overflow'
]

{ #category : 'private' }
Context >> stackPtr [
	"For use only by the SystemTracer and the Debugger, Inspectors etc"
	^ stackp
]

{ #category : 'printing' }
Context >> stackTraceString [
	"Return a string representing the stack trace starting from this context up to the bottom of the stack"

	^ String streamContents: [ :s | self printStackTraceOn: s ]
]

{ #category : 'private' }
Context >> stackp [

	^ stackp
]

{ #category : 'private' }
Context >> stackp: newStackp [
	"Storing into the stack pointer is a potentially dangerous thing.
	This primitive stores nil into any cells that become accessible as a result,
	and it performs the entire operation atomically."
	"Once this primitive is implemented, failure code should cause an error"

	<primitive: 76>
	self error: 'stackp store failure'.
"
	stackp == nil ifTrue: [stackp := 0].
	newStackp > stackp  'effectively checks that it is a number'
		ifTrue: [oldStackp := stackp.
				stackp := newStackp.
				'Nil any newly accessible cells'
				oldStackp + 1 to: stackp do: [:i | self at: i put: nil]]
		ifFalse: [stackp := newStackp]
"
]

{ #category : 'private' }
Context >> startpc [
	^closureOrNil
		ifNil:	[self compiledCode initialPC]
		ifNotNil: [closureOrNil startpc]
]

{ #category : 'controlling' }
Context >> stepToCallee [
	"Step to callee or sender"
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| context |
	context := self.
	[ (context := context step) == self ] whileTrue.
	^ context
]

{ #category : 'controlling' }
Context >> stepUntilSomethingOnStack [
	"Simulate the execution of bytecodes until either sending a message or
	returning a value to the receiver (that is, until switching contexts)."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| context |
	[ stackp = 0 ]
		whileTrue: [
			self isDead ifTrue: [ ^ self ].
			context := self step.
			context == self ifFalse: [
				"Caused by mustBeBoolean handling"
				^context ]]
]

{ #category : 'private - exceptions' }
Context >> swapReceiver: newReceiver [

	receiver := newReceiver
]

{ #category : 'debugger access' }
Context >> swapSender: coroutine [
	"Replace the receiver's sender with coroutine and answer the receiver's
	previous sender. For use in coroutining."

	| oldSender |
	oldSender := sender.
	sender := coroutine.
	^oldSender
]

{ #category : 'accessing' }
Context >> tempAt: index [
	"Answer the value of the temporary variable whose index is the
	 argument, index.  Primitive. Assumes receiver is indexable. Answer the
	 value of an indexable element in the receiver. Fail if the argument index
	 is not an Integer or is out of bounds. Essential. See Object documentation
	 whatIsAPrimitive.  Override the default at: primitive to give latitude to the
	 VM in context management."
	<reflection: 'Stack Manipulation - Context'>
	<primitive: 210>
	^self at: index
]

{ #category : 'accessing' }
Context >> tempAt: index put: value [
	"Store the argument, value, as the temporary variable whose index is the
	 argument, index.  Primitive. Assumes receiver is indexable. Answer the
	 value of an indexable element in the receiver. Fail if the argument index
	 is not an Integer or is out of bounds. Essential. See Object documentation
	 whatIsAPrimitive.  Override the default at:put: primitive to give latitude to
	 the VM in context management."
	<reflection: 'Stack Manipulation - Context'>
	<primitive: 211>
	^self at: index put: value
]

{ #category : 'controlling' }
Context >> terminate [
	"Make myself unresumable."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	
	sender := nil.
	pc := nil
]

{ #category : 'controlling' }
Context >> terminateTo: previousContext [
	"Terminate all the Contexts between me and previousContext, if previousContext is on my Context stack. Make previousContext my sender."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| currentContext sendingContext |
	<primitive: 196>
	(self hasSender: previousContext) ifTrue: [
		currentContext := sender.
		[currentContext == previousContext] whileFalse: [
			sendingContext := currentContext sender.
			currentContext terminate.
			currentContext := sendingContext ]].
	sender := previousContext
]

{ #category : 'controlling' }
Context >> top [
	"Answer the top of the receiver's stack."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	^self at: stackp
]

{ #category : 'private' }
Context >> tryNamedPrimitiveIn: aCompiledMethod for: aReceiver withArgs: arguments [
	<primitive: 218 error: errorCode>
	errorCode ifNotNil: [
		"If errorCode is an integer other than -1 there was a problem with primitive 218,
		 not with the external primitive itself.  -1 indicates a generic failure (where
		 errorCode should be nil) but errorCode = nil means primitive 218 is not implemented.  So
		 interpret -1 to mean the external primitive failed with a nil error code."
		errorCode isInteger
			ifTrue: [
				errorCode = -1
					ifTrue: [ errorCode := nil ]
					ifFalse: [ self primitiveFailed ]].
				^  self class primitiveFailTokenFor: errorCode ].
	
	"Nil error code implies the primitive is not implemented"
	^ self error: 'Cannot execute primitive'
]

{ #category : 'special context access' }
Context >> unwindBlock [
	"unwindContext only. access temporaries from BlockClosure>>#ensure: and BlockClosure>>#ifCurtailed:"

	"The handler is in the first temporary. It is not set yet when the process was preempted as it entered the method:
	then take the argument"
	^ (self tempAt: self numArgs + 1) ifNil: [ self tempAt: self numArgs ]
]

{ #category : 'special context access' }
Context >> unwindComplete [
	"unwindContext only. access temporaries from BlockClosure>>#ensure: and BlockClosure>>#ifCurtailed:"

	"The complete flag is in the second temporary"
	^ self tempAt: self numArgs + 2
]

{ #category : 'special context access' }
Context >> unwindComplete: aBoolean [
	"unwindContext only. access temporaries from BlockClosure>>#ensure: and BlockClosure>>#ifCurtailed:"

	"The complete flag is in the second temporary"
	self tempAt: self numArgs + 2 put: aBoolean
]

{ #category : 'private - exceptions' }
Context >> unwindForTermination [
	"Unwind to execute pending ensure:/ifCurtailed: blocks before terminating active process.
	It assumes that self belongs to the active process. "
	| unwindContext unwindBlock |
	unwindContext := self.
	[ unwindContext := unwindContext findNextUnwindContextUpTo: nil.
	unwindContext isNil ] whileFalse: [
		unwindContext unwindComplete ifNil: [
			"N.B. Unlike Context>>unwindTo: we do not set complete (tempAt: 2) to true."
			unwindBlock := unwindContext unwindBlock.
			self terminateTo: unwindContext.
			unwindBlock value ]].
	self terminateTo: nil
]

{ #category : 'private - exceptions' }
Context >> unwindTo: aContext [
	"Unwind self to aContext to execute pending #ensure:/#ifCurtailed: argument blocks between self
	and aContext. Complete all pending unwind blocks including those currently in the middle of their
	execution; these blocks will just finish their execution. Run all unwinds on their original stack
	using #runUntilReturnFrom:."

	| top ctx outerMost |
	"If the receiver represents a block already halfways through an unwind, complete that unwind block
	first; if there are multiple such nested unwind blocks, try to complete the outer-most one; all nested 
	unwind blocks will be completed in the process; see tests in UnwindTest, testTerminationDuringUnwind. 
	Note: Halfway-through blocks have already set the complete variable (tempAt: 2) in their defining
	#ensure:/#ifCurtailed contexts from nil to true; we'll search for the bottom-most one.
	Note: #findNextUnwindContextUpTo: starts searching from the receiver's sender so we must check 
	whether the receiver itself is an unwind context as well; see testTerminateEnsureAsStackTop."
	ctx := top := self.
	ctx isUnwindContext ifFalse: [ctx := ctx findNextUnwindContextUpTo: aContext].
	[ctx isNil] whileFalse: [
		ctx unwindComplete ifNotNil: [
			outerMost := ctx].
		ctx := ctx findNextUnwindContextUpTo: aContext].
	outerMost ifNotNil: [top := top runUntilReturnFrom: outerMost].
	"By now no halfway-through unwind blocks are on the stack. Create a new top context for each 
	pending unwind block (tempAt: 1) and execute it on the unwind block's stack to execute non-local 
	returns correctly. Cf. the unwind pattern in #resume:through:. In #unwindTo, using #value instead of 
	#runUntilReturnFrom: would lead to an incorrect evaluation of non-local returns on the wrong stack. 
	Note: top points to the former outerMost sender now, i.e. to the next unexplored context."
	ctx := top ifNil: [^self].
	ctx isUnwindContext ifFalse: [ctx := ctx findNextUnwindContextUpTo: aContext].
	[ctx isNil] whileFalse: [
		ctx unwindComplete ifNil: [
			ctx unwindComplete: true.
			top := ctx unwindBlock asContextWithSender: ctx.
			top runUntilReturnFrom: top].
		ctx := ctx findNextUnwindContextUpTo: aContext]
]

{ #category : 'enumerating' }
Context >> withSendersDo: aBlock [

	| current |
	current := self.
	[ current isNotNil ] whileTrue: [
			aBlock value: current.
			current := current sender ]
]
