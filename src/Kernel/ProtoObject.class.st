"
ProtoObject establishes minimal behavior required of any object in Pharo, even objects that should balk at normal object behavior. 

Generally these are proxy objects designed to read themselves in from the disk, or to perform some wrapper behavior, before responding to a message. 

ProtoObject has no instance variables, nor should any be added.
"
Class {
	#name : 'ProtoObject',
	#superclass : 'nil',
	#category : 'Kernel-Objects',
	#package : 'Kernel',
	#tag : 'Objects'
}

{ #category : 'comparing' }
ProtoObject >> == anObject [
	"Primitive. Answer whether the receiver and the argument are the same
	object (have the same object pointer). Do not redefine the message == in
	any other class! Essential. No Lookup. Do not override in any subclass.
	See Object documentation whatIsAPrimitive."

	<primitive: 110>
	self primitiveFailed
]

{ #category : 'reflective operations' }
ProtoObject >> basicIdentityHash [
	"Answer a 22 bits unsigned SmallInteger whose value is related to the receiver's identity.

	Primitive. Fails if the receiver is an immediate. Essential.
	See Object documentation whatIsAPrimitive.

	Do not override, use #identityHash instead"

	<reflection: 'Object Inspection - Accessing object identity'>
	<primitive: 75>
	self primitiveFailed
]

{ #category : 'reflective operations' }
ProtoObject >> become: otherObject [
	"Primitive. Swap the object pointers of the receiver and the argument.
	All variables in the entire system that used to point to the
	receiver now point to the argument, and vice-versa.
	Fails if either object is a SmallInteger"
	<reflection: 'Chasing and swapping pointers - Bulk pointer swapping'>
	{self} elementsExchangeIdentityWith: {otherObject}
]

{ #category : 'reflective operations' }
ProtoObject >> becomeForward: otherObject [
	"Primitive. All variables in the entire system that used to point
	to the receiver now point to the argument.
	When the argument is an immediate or read-only object, its identity hash
	cannot be modified, so the receiver's identity hash is not copied.
	Direct subclasses of ProtoObject do not necessarily understand #isReadOnlyObject,
	so they keep copyHash: true; callers targeting a read-only ProtoObject subclass
	should use #becomeForward:copyHash: directly.
	Fails if the receiver is an immediate or read-only object."
	<reflection: 'Chasing and swapping pointers - Bulk pointer swapping'>
	| copyHash |
	copyHash := otherObject isImmediateObject not
		and: [ (otherObject class == Object or: [ otherObject class inheritsFrom: Object ]) not
			or: [ otherObject isReadOnlyObject not ] ].
	self becomeForward: otherObject copyHash: copyHash
]

{ #category : 'reflective operations' }
ProtoObject >> becomeForward: otherObject copyHash: copyHash [
	"Primitive. All variables in the entire system that used to point to the receiver now point to the argument.
	If copyHash is true, the argument's identity hash bits will be set to those of the receiver.
	Fails if either argument is a SmallInteger."
	<reflection: 'Chasing and swapping pointers - Bulk pointer swapping'>
	{self} elementsForwardIdentityTo: {otherObject} copyHash: copyHash
]

{ #category : 'reflective operations' }
ProtoObject >> cannotInterpret: aMessage [
	 "Handle the fact that there was an attempt to send the given message to the receiver but a null methodDictionary was encountered while looking up the message selector.  Hopefully this is the result of encountering a stub for a swapped out class which induces this exception on purpose."

"If this is the result of encountering a swap-out stub, then simulating the lookup in Smalltalk should suffice to install the class properly, and the message may be resent."

	<reflection: 'Message sending and code execution - Control message passing'>
	(self class lookupSelector: aMessage selector) ifNotNil:
		["Simulated lookup succeeded -- resend the message."
		^ aMessage sentTo: self].

	"Could not recover by simulated lookup -- it's an error"
	Error signal: 'MethodDictionary fault'.

	"Try again in case an error handler fixed things"
	^ aMessage sentTo: self
]

{ #category : 'class membership' }
ProtoObject >> class [
	"Primitive. Answer the object which is the receiver's class. Essential. See
	Object documentation whatIsAPrimitive."
	<reflection: 'Object Inspection - Accessing object class'>
	<primitive: 111>
	self primitiveFailed
]

{ #category : 'reflective operations' }
ProtoObject >> doesNotUnderstand: aMessage [

	<reflection: 'Message sending and code execution - Control message passing'>
	<debuggerCompleteToSender>
	<dnuEntryPoint>

	^ MessageNotUnderstood new
		message: aMessage;
		receiver: self;
		signal
]

{ #category : 'executing' }
ProtoObject >> executeMethod: compiledMethod [
	<reflection: 'Message sending and code execution - Arbitrary method/primitive execution'>
	^ self withArgs: #( ) executeMethod: compiledMethod
]

{ #category : 'flagging' }
ProtoObject >> flag: aSymbol [

	"Send this message, with a relevant symbol as argument, to flag a message for subsequent retrieval.  For example, you might put the following line in a number of messages:
	self flag: #returnHereUrgently
	Then, to retrieve all such messages, browse all senders of #returnHereUrgently."
]

{ #category : 'comparing' }
ProtoObject >> identityHash [
	"Answer a SmallInteger whose value is related to the receiver's identity.
	 This method must not be overridden, except by SmallInteger.  As of
	 2014, the 32-bit Spur VM has 22 bits of hash and 31-bit SmallIntegers
	 (30 bits + 1 sign bit).  Shifting by 8 will not create large integers.

	 Do not override."
	<reflection: 'Object Inspection - Accessing object identity'>
	^self basicIdentityHash bitShift: 8
]

{ #category : 'testing' }
ProtoObject >> ifNil: nilBlock [
	"Return self, or evaluate the block if I'm == nil (q.v.)"
	"Might be compiled inline for speed, see ASTMessageNode>>#isInlineIfNil"
	^ self
]

{ #category : 'testing' }
ProtoObject >> ifNil: nilBlock ifNotNil: ifNotNilBlock [
	"If the receiver is not nil, pass it as argument to the ifNotNilBlock block. else execute the nilBlock block"
	"Might be compiled inline for speed, see ASTMessageNode>>#isInlineIfNil"

	"(nil ifNil: [42] ifNotNil: [:o | o +3 ] ) >>> 42"
	"(3  ifNil: [42] ifNotNil: [:o | o +3 ]) >>> 6"

	^ ifNotNilBlock cull: self
]

{ #category : 'testing' }
ProtoObject >> ifNotNil: ifNotNilBlock [
	"Evaluate the block, unless I'm == nil (q.v.). If the receiver is not nil, pass it as argument to the block."
	"Might be compiled inline for speed, see ASTMessageNode>>#isInlineIfNil"

	"(2 ifNotNil: [ :o | o + 3]) >>> 5"
	"(nil ifNotNil: [:o | o +3 ]) >>> nil"

	^ ifNotNilBlock cull: self
]

{ #category : 'testing' }
ProtoObject >> ifNotNil: ifNotNilBlock ifNil: nilBlock [
	"If the receiver is not nil, pass it as argument to the ifNotNilBlock block. else execute the nilBlock block"
	"Might be compiled inline for speed, see ASTMessageNode>>#isInlineIfNil"

	"(nil ifNotNil: [:o | o +3 ] ifNil: [42]) >>> 42"
	"(3 ifNotNil: [:o | o +3 ] ifNil: [42]) >>> 6"

	^ ifNotNilBlock cull: self
]

{ #category : 'initialization' }
ProtoObject >> initialize [
	"Subclasses should redefine this method to perform initializations on instance creation"
]

{ #category : 'introspection' }
ProtoObject >> instVarsInclude: anObject [
"Answers true if anObject is among my named or indexed instance variables, and false otherwise"
	<reflection: 'Object Inspection - State inspection'>
	<primitive: 132>
	1 to: self class instSize do:
		[:i | (thisContext object: self instVarAt: i) == anObject ifTrue: [^ true]].
	1 to: (thisContext objectSize: self) do:
		[:i | (thisContext object: self basicAt: i) == anObject ifTrue: [^ true]].
	^ false
]

{ #category : 'testing' }
ProtoObject >> isImmediateObject [
	^ self class isImmediateClass
]

{ #category : 'testing' }
ProtoObject >> isNil [
	"Coerces nil to true and everything else to false."

	^false
]

{ #category : 'write barrier' }
ProtoObject >> modificationForbiddenFor: selector index: index value: value [
	^ (ModificationForbidden
		for: self
		at: index
		with: value
		retrySelector: selector) signal
]

{ #category : 'write barrier' }
ProtoObject >> modificationForbiddenFor: selector value: value [
	^ self modificationForbiddenFor: selector index: nil value: value
]

{ #category : 'block support' }
ProtoObject >> mustBeBoolean [
	"Catches attempts to test truth of non-Booleans.  This message is sent from the VM.  The sending context is rewound to just before the jump causing this exception."

	^ self mustBeBooleanHandler mustBeBooleanIn: thisContext sender
]

{ #category : 'block support' }
ProtoObject >> mustBeBooleanHandler [

	^ NonBooleanReceiver mustBeBooleanHandler ifNil: [ self ]
]

{ #category : 'block support' }
ProtoObject >> mustBeBooleanIn: context [
	"context is the where the non-boolean error occurred. Rewind context to before jump then raise error."

	"Some constructs are optimized in the compiler :
	#whileTrue:
	#whileFalse:
	#ifTrue:
	#ifFalse:
	#ifTrue:ifFalse:
	#ifFalse:ifTrue:
	So you cannot by default use them on non boolean objects."

	"If you really need to use optimized constructs, you can enable Opal compiler and do one of the following :
		- recompile your method with the pragma : <compilerOptions: #(+ optIlineNone)>
		- recompile your class with the method : MyClass class>>compiler
			^ super compiler options: #(+ optIlineNone)
		- enable the option mustBeBooleanDeOptimize to call mustBeBooleanDeOptimizeIn: instead of this method "

	| proceedValue |

	"Set the pc back to the point just before the conditional jump that set off the must be boolean"
	context pc: context instructionStream previousPc.
	proceedValue := NonBooleanReceiver new
		object: self;
		signal: 'proceed for truth.'.
	^ proceedValue ~~ false
]

{ #category : 'memory scanning' }
ProtoObject >> nextInstance [
	"Primitive. Answer the next instance after the receiver in the
	enumeration of all instances of this class. Fails if all instances have been
	enumerated. Essential. See Object documentation whatIsAPrimitive."
	<reflection: 'Memory Scanning - Instances of a class'>
	<primitive: 78>
	^nil
]

{ #category : 'memory scanning' }
ProtoObject >> nextObject [
	"Primitive. Answer the next object after the receiver in the
	enumeration of all objects. Return 0 when all objects have been
	enumerated."
	<reflection: 'Memory Scanning'>
	<primitive: 139>
	self primitiveFailed
]

{ #category : 'pointing to' }
ProtoObject >> pointersTo [
	<reflection: 'Chasing and swapping pointers - Find pointers to'>
	^self pointersToExcept: #()
]

{ #category : 'pointing to' }
ProtoObject >> pointersToAmong: aCollectionOfObjects [
	"Meant to be used as:
	Smalltalk garbageCollect.
	objs := SystemNavigation default allObjects.
	anyObject pointersToAmong: objs.
	otherObject pointersToAmong: objs.

	Avoid multiple calls to allObjects Primitive and multiple gcs.
	"
	<reflection: 'Chasing and swapping pointers - Find pointers to'>
	^ self pointersToExcept: #() among: aCollectionOfObjects
]

{ #category : 'pointing to' }
ProtoObject >> pointersToExcept: objectsToExclude [
	"Find all objects in the system that hold a pointer to me, excluding those listed"
	<reflection: 'Chasing and swapping pointers - Find pointers to'>

	| c pointers objectsToAlwaysExclude closure|
	Smalltalk garbageCollect.
	pointers := OrderedCollection new.
	closure := [ :e | (e pointsTo: self) ifTrue: [ pointers add: e ]  ].
	SystemNavigation default allObjectsDo: closure.

	objectsToAlwaysExclude := {
		thisContext.
		thisContext sender.
		thisContext sender sender.
		closure.
		objectsToExclude.
	}.
	c := thisContext.
	^(pointers removeAllSuchThat: [ :ea |
		(ea == thisContext sender) or: [ "warning: this expression is dependent on closure structure of this method"
			(objectsToAlwaysExclude identityIncludes: ea)
				or: [objectsToExclude identityIncludes: ea ]] ]) asArray
]

{ #category : 'pointing to' }
ProtoObject >> pointersToExcept: objectsToExclude among: aCollectionOfObjects [
	"Find all objects in the system that hold a pointer to me, excluding those listed.
	This method is meant to be a faster solution if used several times on several objects rather than calling the GC multiples times.
	See pointersToExcept: for usage.
	"
	<reflection: 'Chasing and swapping pointers - Find pointers to'>
	| pointers objectsToAlwaysExclude |
	pointers := OrderedCollection new.
	pointers := aCollectionOfObjects select: [ :e | e pointsTo: self ].
	objectsToAlwaysExclude := {thisContext.
	thisContext sender.
	thisContext sender sender.
	objectsToExclude}.
	^ (pointers
		removeAllSuchThat: [ :ea |
			ea == thisContext sender
				or:
					[ "warning: this expression is dependent on closure structure of this method"
					(objectsToAlwaysExclude identityIncludes: ea)
						or: [ objectsToExclude identityIncludes: ea ] ] ]) asArray
]

{ #category : 'pointing to' }
ProtoObject >> pointsTo: anObject [
	"Answers true if I hold a reference to anObject, or false otherwise.
	Note: an object points to the class via the header"
	<reflection: 'Chasing and swapping pointers - Find pointers to'>
	^ (self instVarsInclude: anObject) or: [ ^self class == anObject]
]

{ #category : 'primitive failure' }
ProtoObject >> primitiveFail [
	"primitiveFail may be invoked by certain methods whose code is translated in C. In such a case primitiveFail and not primitiveFailed
	 should be invoked. The reason is that this code is translated to C by VMMaker. #primitiveFail is
	implemented in Interpreter of VMMaker."

	^ self primitiveFailed
]

{ #category : 'primitive failure' }
ProtoObject >> primitiveFailed [
	"Announce that a primitive has failed and there is no appropriate Smalltalk code to run."

	self primitiveFailed: thisContext sender selector
]

{ #category : 'primitive failure' }
ProtoObject >> primitiveFailed: selector [
	"Announce that a primitive has failed and there is no appropriate Smalltalk code to run."

	PrimitiveFailed signalFor: selector
]

{ #category : 'apply primitives' }
ProtoObject >> tryPrimitive: primIndex withArgs: argumentArray [
	"This method is a template that the Smalltalk simulator uses to
	execute primitives. See Object documentation whatIsAPrimitive."
	<reflection: 'Message sending and code execution - Arbitrary method/primitive execution'>
	<primitive: 118 error: code >
	^ Context primitiveFailTokenFor: code
]

{ #category : 'executing' }
ProtoObject >> withArgs: argArray executeMethod: compiledMethod [
	"Execute compiledMethod against the receiver and args in argArray"
	<reflection: 'Message sending and code execution - Arbitrary method/primitive execution'>
	<primitive: 188>
	self primitiveFailed
]

{ #category : 'comparing' }
ProtoObject >> ~~ anObject [
	"Primitive. Answer whether the receiver and the argument are different objects
	(do not have the same object pointer). Do not redefine the message ~~ in
	any other class! Optional (Assuming == is essential). No Lookup. Do not override in any subclass.
	See Object documentation whatIsAPrimitive."

	<primitive: 169>
	self == anObject
		ifTrue: [^ false]
		ifFalse: [^ true]
]
