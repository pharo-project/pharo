"
A visitor that does the typing for better completion. No type guessing, just using the information that's already known to the system
"
Class {
	#name : 'CoTypingVisitor',
	#superclass : 'OCProgramNodeVisitor',
	#instVars : [
		'typeStack'
	],
	#category : 'NECompletion-Model',
	#package : 'NECompletion',
	#tag : 'Model'
}

{ #category : 'initialization' }
CoTypingVisitor >> initialize [

	super initialize.
	typeStack := Stack new.
	typeStack push: Dictionary new
]

{ #category : 'visiting' }
CoTypingVisitor >> visitArrayNode: aLiteralNode [
	 aLiteralNode propertyAt: #type put: Array
]

{ #category : 'visiting' }
CoTypingVisitor >> visitAssignmentNode: anAssignmentNode [
	"if not a temporary variable - return.
	if no type return.
	add type of a variable to a dictionary with the key being the variable's name"

	| variableType |
	super visitAssignmentNode: anAssignmentNode.
	anAssignmentNode variable isTempVariable ifFalse: [ ^self ].
   (anAssignmentNode value hasProperty: #type) ifFalse: [ ^self ].
	variableType := anAssignmentNode value propertyAt: #type.
	typeStack top at: anAssignmentNode variable name put: variableType
]

{ #category : 'visiting' }
CoTypingVisitor >> visitBlockNode: aBlockNode [
	"inside a stack we push a copy of an already existing dictionary (with the state of variables before the block) because in the block we want to know the previous state of variables, and then if inside the block the type of the variable changes we update our copy. after the block exit if the variable type has changed explicitly again, then we take after-block change, otherwise we take the last before-block type and the last inside-block type and if they are the same the type stays the same, otherwise it's updated to their common superclass, because we don't know if the block executes so want suggestions from either"
	| stackTop |
	typeStack push: typeStack top copy.
	super visitBlockNode: aBlockNode.
	stackTop := typeStack pop.
	stackTop keysDo: [ :name |
			| type1 type2 |
			type2 := stackTop at: name.
			(typeStack top includesKey: name)
				ifFalse: [ typeStack top at: name put: type2 ]
				ifTrue: [ type1 := typeStack top at: name.
					type1 == type2 ifFalse: [ typeStack top at: name put: (type2 commonSuperclassWith: type1) ] ] ].
	aBlockNode propertyAt: #type put: BlockClosure
]

{ #category : 'visiting' }
CoTypingVisitor >> visitGlobalNode: aGlobalNode [
	aGlobalNode binding ifNotNil: [ :binding |
		aGlobalNode
			propertyAt: #type
			put: binding read class ]
]

{ #category : 'visiting' }
CoTypingVisitor >> visitLiteralArrayNode: aLiteralNode [
	super visitLiteralArrayNode: aLiteralNode.
	aLiteralNode
		propertyAt: #type
		put: (aLiteralNode isForByteArray
			ifTrue: [ ByteArray ]
			ifFalse: [ Array ])
]

{ #category : 'visiting' }
CoTypingVisitor >> visitLiteralNode: aLiteralNode [
	 aLiteralNode propertyAt: #type put: aLiteralNode value class
]

{ #category : 'visiting' }
CoTypingVisitor >> visitSelfNode: aSelfNode [
	aSelfNode methodNode ifNotNil: [ :methodNode |
		methodNode methodClass ifNotNil: [ :cls |
			aSelfNode propertyAt: #type put: cls ] ]
]

{ #category : 'visiting' }
CoTypingVisitor >> visitSuperNode: aSuperNode [
	| class |
	class := aSuperNode methodNode ifNotNil: [ :methodNode | methodNode methodClass ].
	"the type of super of a Trait, DoIt, or ProtoObject is not known"
	(class isNil or: [ class isTrait ]) ifTrue: [ ^ self ].
	class superclass ifNotNil: [ :superclass |
		aSuperNode propertyAt: #type put: superclass ]
]

{ #category : 'visiting' }
CoTypingVisitor >> visitTemporaryNode: aTemporaryNode [
	(typeStack top includesKey: aTemporaryNode name) ifFalse: [^self ].
	aTemporaryNode propertyAt: #type put: (typeStack top at: aTemporaryNode name)
]
