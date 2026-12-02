Extension { #name : 'Context' }

{ #category : '*System-Interpreter' }
Context >> blockReturnConstant: value [
	"Simulate the interpreter's action when a ReturnConstantToCaller
	bytecode is
	encountered in the receiver. This should only happen in a closure
	activation. "
	self assert: closureOrNil isClosure.
	^ self return: value from: self
]

{ #category : '*System-Interpreter' }
Context >> blockReturnTop [
	"Simulate the interpreter's action when a ReturnTopOfStackToCaller bytecode is
	 encountered in the receiver.  This should only happen in a closure activation."
	[closureOrNil isClosure] assert.
	^self return: self pop from: self
]

{ #category : '*System-Interpreter' }
Context >> callPrimitive: primNumber [
	| res |
	res := receiver tryPrimitive: primNumber withArgs: self arguments.
	primNumber >= (1 << 15) ifTrue: [ "inlined primitive, cannot fail" ^ self push: res ].  
	"regular primitive. Always at the beginning of methods."
	(self isFailToken: res) ifTrue: [ "keeps interpreting the method" ^ self ].
	self push: res.
	self methodReturnTop
]

{ #category : '*System-Interpreter' }
Context >> directedSuperSend: selector numArgs: numArgs [

	| lookupClass arguments currentReceiver |

	lookupClass := self pop superclass.

	arguments := Array new: numArgs.
	numArgs to: 1 by: -1 do: [ :i |
		arguments at: i put: self pop ].

	currentReceiver := self pop.

	^ self send: selector to: currentReceiver with: arguments lookupIn: lookupClass
]

{ #category : '*System-Interpreter' }
Context >> doDup [
	"Simulate the action of a 'duplicate top of stack' bytecode."

	self push: self top
]

{ #category : '*System-Interpreter' }
Context >> doNop [

	"do nothing"
]

{ #category : '*System-Interpreter' }
Context >> doPop [
	"Simulate the action of a 'remove top of stack' bytecode."

	self pop
]

{ #category : '*System-Interpreter' }
Context >> doPrimitive: primitiveIndex method: meth receiver: aReceiver args: arguments [
	"Simulate a primitive method whose index is primitiveIndex.  The simulated receiver and
	 arguments are given as arguments to this message. If successful, push result and return
	 resuming context, else ^ {errCode, PrimitiveFailToken}. Any primitive which provokes
	 execution needs to be intercepted and simulated to avoid execution running away."
	<ignoreNotImplementedSelectors: #(tryInvokeWithArguments: primitiveEnterCriticalSectionOnBehalfOf: primitiveTestAndSetOwnershipOfCriticalSectionOnBehalfOf:)>
	
	| value |
	"Judicious use of primitive 19 (a null primitive that doesn't do anything) prevents
	 the debugger from entering various run-away activities such as spawning a new
	 process, etc.  Injudicious use results in the debugger not being able to debug
	 interesting code, such as the debugger itself.  hence use primitive 19 with care :-)"
	"SystemNavigation new browseAllSelect: [:m| m primitive = 19]"
	"primitiveIndex = 19 ifTrue:	[ | debugSession |
			debugSession := Processor activeProcess newDebugSessionNamed: 'Code simulation error' startedAt: self.
			Smalltalk tools debugger openOn: debugSession withFullView: true]."

	((primitiveIndex between: 201 and: 222)
	 and: [(self objectClass: aReceiver) includesBehavior: BlockClosure]) ifTrue:
		[((primitiveIndex between: 201 and: 205)			 "BlockClosure>>value[:value:...]"
		  or: [primitiveIndex between: 221 and: 222]) ifTrue: "BlockClosure>>valueNoContextSwitch[:]"
			[^aReceiver simulateValueWithArguments: arguments caller: self].
		 primitiveIndex = 206 ifTrue:						"BlockClosure>>valueWithArguments:"
			[^aReceiver simulateValueWithArguments: arguments first caller: self]].

	((primitiveIndex between: 207 and: 209) "FullBlockClosure primitives"
	  and: [(self objectClass: aReceiver) includesBehavior: BlockClosure]) ifTrue:
		[^primitiveIndex = 208
			ifTrue: [aReceiver simulateValueWithArguments: arguments first caller: self]
			ifFalse: [aReceiver simulateValueWithArguments: arguments caller: self]].

	primitiveIndex = 83 ifTrue: "afr 9/11/1998 19:50" "Object>>perform:[with:...]"
		[^self send: arguments first to: aReceiver with: arguments allButFirst super: false].
	primitiveIndex = 84 ifTrue: "afr 9/11/1998 19:50 & eem 8/18/2009 17:04" "Object>>perform:withArguments:"
		[^self send: arguments first to: aReceiver with: (arguments at: 2) lookupIn: (self objectClass: aReceiver)].
	primitiveIndex = 100 ifTrue: "eem 8/18/2009 16:57" "Object>>perform:withArguments:inSuperclass:"
		[arguments size = 3
			ifTrue: [ ^self send: arguments first to: aReceiver with: (arguments at: 2) lookupIn: (arguments at: 3)]
			ifFalse: [ ^self send: (arguments at: 2) to: (arguments at: 1) with: (arguments at: 3) lookupIn: (arguments at: 4) ]
		].

	(primitiveIndex = 88 and: [ aReceiver == Processor activeProcess ])
		ifTrue: ["Process>>suspend"
			"Simulation of suspend primitive should do nothing (with receiver return) by two reasons:
			- if by mistake the receiver is a simulating process itself
				the suspend would stop it and the simulation would hang.
				For example the debugger can hang during stepping over #suspend of real active process.
			- suspend over already suspended process does nothing anyway.
				For example debugger always steps over suspended process"
		^self push: aReceiver ].

	"Mutex>>primitiveEnterCriticalSection
	 Mutex>>primitiveTestAndSetOwnershipOfCriticalSection"
	(primitiveIndex = 186 or: [primitiveIndex = 187]) ifTrue:
		[| active effective |
		 active := Processor activeProcess.
		 effective := active effectiveProcess.
		 "active == effective"
		 value := primitiveIndex = 186
					ifTrue: [aReceiver primitiveEnterCriticalSectionOnBehalfOf: effective]
					ifFalse: [aReceiver primitiveTestAndSetOwnershipOfCriticalSectionOnBehalfOf: effective].
		 ^(self isPrimFailToken: value)
			ifTrue: [value]
			ifFalse: [self push: value]].

	primitiveIndex = 188 ifTrue: "eem 5/27/2008 11:10 Object>>withArgs:executeMethod:"
		[arguments size = 2
			ifTrue: "normal primitive"
				[^Context
					sender: self
					receiver: aReceiver
					method: (arguments at: 2)
					arguments: (arguments at: 1)]
			ifFalse: "mirror primitive"
				[^Context
					sender: self
					receiver: (arguments at: 1)
					method: (arguments at: 3)
					arguments: (arguments at: 2)]
		].
	"Closure primitives"
	(primitiveIndex = 200 and: [self == aReceiver]) ifTrue:
		[^self error: 'embedded block not supported'].

	primitiveIndex = 118 ifTrue: "tryPrimitive:withArgs:; avoid recursing in the VM"
		[(arguments size = 2
		 and: [arguments first isInteger
		 and: [(self objectClass: arguments last) == Array]]) ifFalse:
			[^Context primitiveFailTokenFor: nil].
		 ^self doPrimitive: arguments first method: meth receiver: aReceiver args: arguments last].

	value := primitiveIndex = 120 "FFI method"
				ifTrue: [(meth literalAt: 1) tryInvokeWithArguments: arguments]
				ifFalse:
					[primitiveIndex = 117 "named primitives"
						ifTrue: [self tryNamedPrimitiveIn: meth for: aReceiver withArgs: arguments]
						ifFalse: [aReceiver tryPrimitive: primitiveIndex withArgs: arguments]].

	^(self isPrimFailToken: value)
		ifTrue: [value]
		ifFalse: [self push: value]
]

{ #category : '*System-Interpreter' }
Context >> failPrimitiveWith: maybePrimFailToken [
	"The receiver is a freshly-created context on a primitive method.  Skip the callPrimitive:
	 bytecode and store the primitive fail code if there is one and the method consumes it."
	
	<ignoreNotImplementedSelectors: #(skipCallPrimitive)>
	self skipCallPrimitive.
	((self isPrimFailToken: maybePrimFailToken)
	  and: [method encoderClass isStoreAt: pc in: method]) ifTrue:
		[self at: stackp put: maybePrimFailToken last]
]

{ #category : '*System-Interpreter' }
Context >> jump: distance if: condition withInterpreter: anInterpreter [
	"Simulate the action of a 'conditional jump' bytecode whose offset is the
	argument, distance, and whose condition is the argument, condition."

	| bool |
	bool := self pop.
	(bool == true or: [bool == false]) ifFalse: [
		^self
			send: #mustBeBoolean
			to: bool
			with: {}
			super: false].
	(bool eqv: condition) ifTrue: [self jump: distance withInterpreter: anInterpreter]
]

{ #category : '*System-Interpreter' }
Context >> jump: distance withInterpreter: anInterpreter [
	"Simulate the action of a 'unconditional jump' bytecode whose offset is
	the argument, distance."

	pc := pc + distance.
	anInterpreter pc: pc
]

{ #category : '*System-Interpreter' }
Context >> methodReturnConstant: value [
	"Simulate the action of a 'return constant' bytecode whose value is the
	 argument, value. This corresponds to a source expression like '^0'."

	^self return: value from: self home
]

{ #category : '*System-Interpreter' }
Context >> methodReturnReceiver [
	"Simulate the action of a 'return receiver' bytecode. This corresponds to
	 the source expression '^self'."

	^self return: self receiver from: self home
]

{ #category : '*System-Interpreter' }
Context >> methodReturnTop [

	"Simulate the action of a 'return top of stack' bytecode. This corresponds
	 to source expressions like '^something'."

	^ self return: self pop from: self home
]

{ #category : '*System-Interpreter' }
Context >> popIntoLiteralVariable: value [
	"Simulate the action of bytecode that removes the top of the stack and
	stores it into a literal variable of my method."

	value value: self pop
]

{ #category : '*System-Interpreter' }
Context >> popIntoReceiverVariable: offset [
	"Simulate the action of bytecode that removes the top of the stack and
	stores it into an instance variable of my receiver."

	self object: self receiver instVarAt: offset + 1 put: self pop
]

{ #category : '*System-Interpreter' }
Context >> popIntoRemoteTemp: remoteTempIndex inVectorAt: tempVectorIndex [
	"Simulate the action of bytecode that removes the top of the stack and  stores
	 it into an offset in one of my local variables being used as a remote temp vector."

	(self at: tempVectorIndex + 1) at: remoteTempIndex + 1 put: self pop
]

{ #category : '*System-Interpreter' }
Context >> popIntoTemporaryVariable: offset [
	"Simulate the action of bytecode that removes the top of the stack and
	stores it into one of my temporary variables."

	self at: offset + 1 put: self pop
]

{ #category : '*System-Interpreter' }
Context >> pushActiveContext [
	"Simulate the action of bytecode that pushes the the active context on the
	top of its own stack."

	self push: self
]

{ #category : '*System-Interpreter' }
Context >> pushActiveProcess [
	"Simulate the action of bytecode that pushes the the active Process on the
	top of its own stack."

	self push: Processor activeProcess
]

{ #category : '*System-Interpreter' }
Context >> pushClosureTemps: numTemps [
	numTemps timesRepeat: [ self push: nil ]
]

{ #category : '*System-Interpreter' }
Context >> pushConsArrayWithElements: numElements [
	| array |
	array := Array new: numElements.
	numElements to: 1 by: -1 do: [ :i |
		array at: i put: self pop ].
	self push: array
]

{ #category : '*System-Interpreter' }
Context >> pushConstant: value [
	"Simulate the action of bytecode that pushes the constant, value, on the
	top of the stack."

	self push: value
]

{ #category : '*System-Interpreter' }
Context >> pushFullClosure: compiledBlock numCopied: numCopied receiverOnStack: onStack ignoreOuterContext: ignore [
	| copiedValues cls |
	copiedValues := (1 to: numCopied) collect: [ :i | self pop ].
	self push: (cls := (FullBlockClosure new: numCopied)
		outerContext: (ignore ifFalse: [self]);
		receiver: (onStack ifTrue: [ self pop ] ifFalse: [ receiver ]);
		numArgs: compiledBlock numArgs;
		compiledBlock: compiledBlock;
		yourself).
	copiedValues size to: 1 by: -1 do: [ :i |
		 cls at: copiedValues size - i + 1 put: (copiedValues at: i) ]
]

{ #category : '*System-Interpreter' }
Context >> pushLiteralVariable: value [
	"Simulate the action of bytecode that pushes the contents of the literal
	variable whose index is the argument, index, on the top of the stack."

	self push: value value
]

{ #category : '*System-Interpreter' }
Context >> pushNewArrayOfSize: arraySize [
	self push: (Array new: arraySize)
]

{ #category : '*System-Interpreter' }
Context >> pushReceiver [
	"Simulate the action of bytecode that pushes the active context's receiver
	on the top of the stack."

	self push: self receiver
]

{ #category : '*System-Interpreter' }
Context >> pushReceiverVariable: offset [
	"Simulate the action of bytecode that pushes the contents of the receiver's
	instance variable whose index is the argument, index, on the top of the
	stack."

	self push: (self object: self receiver instVarAt: offset + 1)
]

{ #category : '*System-Interpreter' }
Context >> pushRemoteTemp: remoteTempIndex inVectorAt: tempVectorIndex [
	"Simulate the action of bytecode that pushes the value at remoteTempIndex
	 in one of my local variables being used as a remote temp vector."
	self push: ((self at: tempVectorIndex + 1) at: remoteTempIndex + 1)
]

{ #category : '*System-Interpreter' }
Context >> pushTemporaryVariable: offset [
	"Simulate the action of bytecode that pushes the contents of the
	temporary variable whose index is the argument, index, on the top of
	the stack."

	self push: (self at: offset + 1)
]

{ #category : '*System-Interpreter' }
Context >> send: selector to: rcvr with: arguments lookupIn: lookupClass [
	"Simulate the action of sending a message with selector and arguments
	 to rcvr. The argument, lookupClass, is the class in which to lookup the
	 message.  This is the receiver's class for normal messages, but for super
	 messages it will be some specific class related to the source method."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| meth primIndex val ctxt |
	(meth := lookupClass lookupSelector: selector) ifNil:
		[^self send: #doesNotUnderstand:
				to: rcvr
				with: {Message selector: selector arguments: arguments}
				lookupIn: lookupClass].
	(primIndex := meth primitive) > 0 ifTrue:
		[val := self doPrimitive: primIndex method: meth receiver: rcvr args: arguments.
		 (self isPrimFailToken: val) ifFalse:
			[^val]].
	(selector == #doesNotUnderstand: and: [lookupClass == ProtoObject]) ifTrue:
		[^self error: 'Simulated message ', arguments first selector, ' not understood'].
	ctxt := Context sender: self receiver: rcvr method: meth arguments: arguments.
	primIndex > 0 ifTrue:
		[ctxt failPrimitiveWith: val].
	^ctxt
]

{ #category : '*System-Interpreter' }
Context >> step [
	"Simulate the execution of the receiver's next bytecode. Answer the
	context that would be the active context after this bytecode."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| stream result |
	stream := InstructionStream on: method pc: pc.
	result := stream interpretNextInstructionFor: self.
	^ result
]

{ #category : '*System-Interpreter' }
Context >> stepToCalleeOrNil [
	"Step to callee or sender; step to return and answer nil in case sender cannot be returned to."

	| ctxt |
	ctxt := self.
	[ctxt willFailReturn not and: [(ctxt := ctxt step) == self]] whileTrue.
	ctxt == self ifTrue: [^nil].
	^ctxt
]

{ #category : '*System-Interpreter' }
Context >> storeIntoLiteralVariable: value [
	"Simulate the action of bytecode that stores the top of the stack into a
	literal variable of my method."

	value value: self top
]

{ #category : '*System-Interpreter' }
Context >> storeIntoReceiverVariable: offset [
	"Simulate the action of bytecode that stores the top of the stack into an
	instance variable of my receiver."

	self object: self receiver instVarAt: offset + 1 put: self top
]

{ #category : '*System-Interpreter' }
Context >> storeIntoRemoteTemp: remoteTempIndex inVectorAt: tempVectorIndex [
	"Simulate the action of bytecode that stores the top of the stack at
	 an offset in one of my local variables being used as a remote temp vector."

	(self at: tempVectorIndex + 1) at: remoteTempIndex + 1 put: self top
]

{ #category : '*System-Interpreter' }
Context >> storeIntoTemporaryVariable: offset [
	"Simulate the action of bytecode that stores the top of the stack into one
	of my temporary variables."

	self at: offset + 1 put: self top
]

{ #category : '*System-Interpreter' }
Context >> tryPrimitiveFor: aMethod receiver: aReceiver args: arguments [
	"If this method has a primitive index, then run the primitive and return its result.
	Otherwise (and also if the primitive fails) return PrimitiveFailToken,
	as an indication that the method should be activated and run as bytecodes."
	| primIndex |
	(primIndex := aMethod primitive) = 0
		ifTrue: [ ^ self class primitiveFailToken ].
	^ self doPrimitive: primIndex method: aMethod receiver: aReceiver args: arguments
]

{ #category : '*System-Interpreter' }
Context >> willFailReturn [
	"Answer whether self step will cause an illegal return."

	^(self method encoderClass isReturnAt: pc in: self method) and: [self sender isNil or: [self sender isDead]]
]
