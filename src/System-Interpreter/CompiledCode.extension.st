Extension { #name : 'CompiledCode' }

{ #category : '*System-Interpreter' }
CompiledCode class >> checkIsValidBytecodeEncoder: aBytecodeEncoderSubclass [

	(aBytecodeEncoderSubclass inheritsFrom: BytecodeEncoder) ifFalse:
		[self error: 'A bytecode set encoder is expected to be a subclass of BytecodeEncoder']
]

{ #category : '*System-Interpreter' }
CompiledCode >> encoderClass [
	^ self signFlag
		ifTrue: [ SecondaryBytecodeSetEncoderClass ]
		ifFalse: [ PrimaryBytecodeSetEncoderClass ]
]

{ #category : '*System-Interpreter' }
CompiledCode >> hasSelector: selector specialSelectorIndex: specialOrNil [
	"Answers true if the method refers to the selector.
	 If you don't know what's a special selector, use #hasSelector:.
	 If you do, you may call this method directly to avoid recomputing
	 the special selector index all the time.
	 I traverse the method and all the compiled blocks in the literals"
	
	(self refersToLiteral: selector) ifTrue: [ ^ true ].
	"refersToLiteral: traverses all blocks, but only for non-special literals"
	specialOrNil ifNil: [ ^ false ].
	"if the selector is special, scan all blocks and myself"
	self withAllBlocksDo: [ :aCompiledCode |
		(aCompiledCode scanFor: self encoderClass firstSpecialSelectorByte + specialOrNil)
			ifTrue: [ ^true ] ].
	^false
]

{ #category : '*System-Interpreter' }
CompiledCode >> headerDescription [
	"Answer a description containing the information about the form of the
	receiver and the form of the context needed to run the receiver."

	| s |
	s := '' writeStream.
	self header printOn: s.
	s cr; nextPutAll: '"signFlag: '.
	self signFlag printOn: s.
	s nextPutAll: ' ('.
	self encoderClass name printOn: s.
	s nextPut: $).
	s cr; nextPutAll: 'primitive: '.
	self primitive printOn: s.
	s cr; nextPutAll: ' numArgs: '.
	self numArgs printOn: s.
	s cr; nextPutAll: ' numTemps: '.
	self numTemps printOn: s.
	s cr; nextPutAll: ' numLiterals: '.
	self numLiterals printOn: s.
	s cr; nextPutAll: ' frameSize: '.
	self frameSize printOn: s.
	s nextPut: $"; cr.
	^ s contents
]

{ #category : '*System-Interpreter' }
CompiledCode class >> initializeEncoderClasses [

	SecondaryBytecodeSetEncoderClass := EncoderForSistaV1
]

{ #category : '*System-Interpreter' }
CompiledCode class >> installPrimaryBytecodeSet: aBytecodeEncoderSubclass [

	PrimaryBytecodeSetEncoderClass == aBytecodeEncoderSubclass ifTrue:
		[ ^self ].
	self checkIsValidBytecodeEncoder: aBytecodeEncoderSubclass.
	self checkBytecodeSetConflictsInMethodsWith: [:m|
		m usesPrimaryBytecodeSet and: [m encoderClass ~~ aBytecodeEncoderSubclass]].
	PrimaryBytecodeSetEncoderClass := aBytecodeEncoderSubclass
]

{ #category : '*System-Interpreter' }
CompiledCode class >> installSecondaryBytecodeSet: aBytecodeEncoderSubclass [

	PrimaryBytecodeSetEncoderClass == aBytecodeEncoderSubclass ifTrue:
		[ ^ self ].
	self checkIsValidBytecodeEncoder: aBytecodeEncoderSubclass.
	self checkBytecodeSetConflictsInMethodsWith: [ :m |
		m usesSecondaryBytecodeSet and: [ m encoderClass ~~ aBytecodeEncoderSubclass ] ].
	SecondaryBytecodeSetEncoderClass := aBytecodeEncoderSubclass
]

{ #category : '*System-Interpreter' }
CompiledCode >> localMessages [
	"Answer a Set of all the message selectors sent by this method."

	<reflection: 'Structural queries on methods - Method element references'>
	| scanner aSet |
	aSet := IdentitySet new.
	scanner := InstructionStream on: self.
	scanner scanFor: [ :x |
		| selectorOrSelf |
		(selectorOrSelf := scanner selectorToSendOrSelf) isSymbol
			ifTrue: [ aSet add: selectorOrSelf ].
		false "keep scanning" ].
	^ aSet
]

{ #category : '*System-Interpreter' }
CompiledCode >> localReadsRef: literalAssociation [
	"Answer whether the receiver loads the argument."
	| litIndex scanner |
	(litIndex := self indexOfLiteral: literalAssociation) = 0 ifTrue:
		[^false].
	litIndex := litIndex - 1.
	^(scanner := InstructionStream on: self) scanFor: (self encoderClass bindingReadScanBlockFor: litIndex using: scanner)
]

{ #category : '*System-Interpreter' }
CompiledCode >> localReadsSelf [
	^ self encoderClass readsSelfFor: self
]

{ #category : '*System-Interpreter' }
CompiledCode >> localReadsThisContext [
	^ self encoderClass readsThisContextFor: self
]

{ #category : '*System-Interpreter' }
CompiledCode >> localSendsToSuper [
	^ self encoderClass sendsToSuperFor: self
]

{ #category : '*System-Interpreter' }
CompiledCode >> localWritesRef: literalAssociation [
	"Answer whether the receiver stores into the argument."
	| litIndex scanner |
	(litIndex := self indexOfLiteral: literalAssociation) = 0 ifTrue:
		[^false].
	litIndex := litIndex - 1.
	^(scanner := InstructionStream on: self) scanFor: (self encoderClass bindingWriteScanBlockFor: litIndex using: scanner)
]

{ #category : '*System-Interpreter' }
CompiledCode >> pcPreviousTo: pc [
	| scanner prevPc |
	pc > self endPC ifTrue: [^self endPC].
	scanner := InstructionStream on: self.
	[scanner pc < pc] whileTrue: [
		prevPc := scanner pc.
		scanner advanceToFollowingPc ].
	^prevPc
]

{ #category : '*System-Interpreter' }
CompiledCode >> readsField: varIndex [
	"Answer whether the receiver loads the instance variable indexed by the argument."
	| varIndexCode scanner |
	varIndexCode := varIndex - 1.
	((scanner := InstructionStream on: self) scanFor: (self encoderClass instVarReadScanBlockFor: varIndexCode using: scanner)) ifTrue: [ ^ true ].
	^ self innerCompiledBlocksAnySatisfy: [ :cb | cb readsField: varIndex ]
]

{ #category : '*System-Interpreter' }
CompiledCode >> scanFor: byte [
	"Answer whether the receiver contains the argument as a bytecode."

	^ (InstructionStream on: self) scanFor: [:instr | instr = byte]
]

{ #category : '*System-Interpreter' }
CompiledCode >> writesField: varIndex [
	"Answer whether the receiver stores into the instance variable indexed by the argument."

	| varIndexCode scanner |
	varIndexCode := varIndex - 1.
	((scanner := InstructionStream on: self) scanFor: (self encoderClass instVarWriteScanBlockFor: varIndexCode using: scanner)) ifTrue: [ ^ true ].
	^ self innerCompiledBlocksAnySatisfy: [ :cb | cb writesField: varIndex ]
]
