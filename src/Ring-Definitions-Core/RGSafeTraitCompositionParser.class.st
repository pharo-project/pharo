"
I safely parse Pharo trait composition source strings into TaAbstractComposition objects by walking the OCParser AST without invoking the compiler or evaluating arbitrary Smalltalk expressions.
"
Class {
	#name : 'RGSafeTraitCompositionParser',
	#superclass : 'Object',
	#instVars : [
		'environment'
	],
	#category : 'Ring-Definitions-Core-Base',
	#package : 'Ring-Definitions-Core',
	#tag : 'Base'
}

{ #category : 'evaluating' }
RGSafeTraitCompositionParser >> applyAliasOrPrecedenceOperator: selector to: composition with: rhs [

	selector = #@ ifTrue: [
		(self isAssociationArray: rhs)
			ifFalse: [ self error: 'Trait alias requires an Array of Symbol associations' ].
		^ composition @ rhs ].
	selector = #@= ifTrue: [
		(self isSymbolAssociation: rhs)
			ifFalse: [ self error: 'Trait deep alias requires a Symbol association' ].
		^ composition @= rhs ].
	selector = #@@ ifTrue: [
		(self isAssociationArray: rhs)
			ifFalse: [ self error: 'Trait slot rename requires an Array of Symbol associations' ].
		^ composition @@ rhs ].
	selector = #withPrecedenceOf: ifTrue: [
		(self isCompositionOperand: rhs)
			ifFalse: [ self error: 'Trait precedence requires a trait operand' ].
		^ composition withPrecedenceOf: rhs ].
	self error: 'Disallowed selector in trait composition: ' , selector asString
]

{ #category : 'evaluating' }
RGSafeTraitCompositionParser >> applyBinaryOperator: selector to: lhs with: rhs [

	selector = #-> ifTrue: [
		(lhs isSymbol and: [ rhs isSymbol ])
			ifFalse: [ self error: 'Trait alias association requires Symbol operands' ].
		^ lhs -> rhs ].
	(self isCompositionOperand: lhs)
		ifFalse: [ self error: 'Trait composition operator requires a trait receiver' ].
	selector = #+ ifTrue: [
		(self isCompositionOperand: rhs)
			ifFalse: [ self error: 'Trait sequence requires a trait operand' ].
		^ lhs asTraitComposition + rhs asTraitComposition ].
	selector = #, ifTrue: [
		(self isCompositionOperand: rhs)
			ifFalse: [ self error: 'Trait sequence requires a trait operand' ].
		^ lhs asTraitComposition , rhs asTraitComposition ].
	^ self applyExclusionOperator: selector to: lhs asTraitComposition with: rhs
]

{ #category : 'evaluating' }
RGSafeTraitCompositionParser >> applyExclusionOperator: selector to: composition with: rhs [

	selector = #- ifTrue: [
		(self isSymbolOrSymbolArray: rhs)
			ifFalse: [ self error: 'Trait method exclusion requires Symbol or Array of Symbols' ].
		^ composition - rhs ].
	selector = #-- ifTrue: [
		(self isSymbolOrSymbolArray: rhs)
			ifFalse: [ self error: 'Trait slot exclusion requires Symbol or Array of Symbols' ].
		^ composition -- (rhs isArray ifTrue: [ rhs ] ifFalse: [ { rhs } ]) ].
	^ self applyAliasOrPrecedenceOperator: selector to: composition with: rhs
]

{ #category : 'evaluating' }
RGSafeTraitCompositionParser >> evaluateMessageNode: aMessageNode [

	| lhs rhs |
	aMessageNode selector = #classTrait ifTrue: [
		aMessageNode arguments ifNotEmpty: [
			self error: 'Invalid arguments to #classTrait' ].
		lhs := self evaluateNode: aMessageNode receiver.
		lhs isTrait ifFalse: [
			self error: '#classTrait receiver must be a Trait' ].
		^ lhs classTrait ].
	aMessageNode arguments size = 1 ifFalse: [
		self error: 'Disallowed message in trait composition: ' , aMessageNode selector asString ].
	lhs := self evaluateNode: aMessageNode receiver.
	rhs := self evaluateNode: aMessageNode arguments first.
	^ self applyBinaryOperator: aMessageNode selector to: lhs with: rhs
]

{ #category : 'evaluating' }
RGSafeTraitCompositionParser >> evaluateNode: aNode [

	aNode isVariable ifTrue: [ ^ self resolveTraitNamed: aNode name asSymbol ].
	aNode isDynamicArray ifTrue: [
		^ (aNode statements collect: [ :each | self evaluateNode: each ]) asArray ].
	aNode isLiteralArray ifTrue: [
		^ (aNode contents collect: [ :each | self evaluateNode: each ]) asArray ].
	aNode isLiteralNode ifTrue: [
		aNode value isSymbol ifFalse: [
			self error: 'Only Symbol literals are allowed in trait compositions' ].
		^ aNode value ].
	aNode isMessage ifTrue: [ ^ self evaluateMessageNode: aNode ].
	self error: 'Disallowed syntax in trait composition'
]

{ #category : 'testing' }
RGSafeTraitCompositionParser >> isAssociationArray: anObject [

	^ anObject isArray and: [
		anObject allSatisfy: [ :each | self isSymbolAssociation: each ] ]
]

{ #category : 'testing' }
RGSafeTraitCompositionParser >> isCompositionOperand: anObject [

	anObject isTrait ifTrue: [ ^ true ].
	(anObject class inheritsFrom: TaAbstractComposition) ifTrue: [ ^ true ].
	^ anObject isArray and: [
		anObject allSatisfy: [ :each | self isCompositionOperand: each ] ]
]

{ #category : 'testing' }
RGSafeTraitCompositionParser >> isSymbolAssociation: anObject [

	^ anObject class == Association and: [
		anObject key isSymbol and: [ anObject value isSymbol ] ]
]

{ #category : 'testing' }
RGSafeTraitCompositionParser >> isSymbolOrSymbolArray: anObject [

	anObject isSymbol ifTrue: [ ^ true ].
	^ anObject isArray and: [ anObject allSatisfy: #isSymbol ]
]

{ #category : 'parsing' }
RGSafeTraitCompositionParser >> parse: sourceString in: anEnvironment [

	| trimmed ast result |
	environment := anEnvironment ifNil: [ self class environment ].
	trimmed := sourceString ifNil: [ '' ] ifNotNil: [ sourceString trimBoth ].
	(#( '' '{}' '#()' ) includes: trimmed)
		ifTrue: [ ^ TaEmptyComposition new ].
	ast := OCParser parseExpression: trimmed.
	result := self evaluateNode: ast.
	(self isCompositionOperand: result)
		ifTrue: [ ^ result asTraitComposition ].
	self error: 'Invalid trait composition expression'
]

{ #category : 'resolving' }
RGSafeTraitCompositionParser >> resolveTraitNamed: aSymbol [

	| candidate |
	candidate := environment isRingObject
		ifTrue: [
			(environment traitNamed: aSymbol)
				ifNotNil: [ :ringTrait |
					ringTrait realClass ifNil: [ self class environment at: aSymbol ] ]
				ifNil: [ self class environment at: aSymbol ] ]
		ifFalse: [ environment at: aSymbol ].
	candidate isTrait
		ifFalse: [ self error: 'Non-trait binding in trait composition: ' , aSymbol asString ].
	^ candidate
]
