"
I read a fluid class definition that a file installs, without evaluating it:

	(Object << #Foo
		slots: { #x };
		tag: 'Bar';
		package: 'Baz') install

I am for the tools that describe the code of a file without loading it. The classes that the definition names do not have to exist.

	FluidDefinition readFrom: '(Object << #Foo package: ''Baz'') install' ifNone: [ nil ]
"
Class {
	#name : 'FluidDefinition',
	#superclass : 'Object',
	#instVars : [
		'header',
		'parts'
	],
	#category : 'CodeImport-Base',
	#package : 'CodeImport',
	#tag : 'Base'
}

{ #category : 'instance creation' }
FluidDefinition class >> readFrom: aString ifNone: aBlock [
	"Answer the value of the block when the string is not a fluid definition followed by install"

	| tree |
	tree := OCParser parseExpression: aString onError: [ ^ aBlock value ].
	(tree isMessage and: [ tree selector = #install ]) ifFalse: [ ^ aBlock value ].
	^ self new
		  readNode: tree receiver ifNone: [ ^ aBlock value ];
		  yourself
]

{ #category : 'accessing' }
FluidDefinition >> className [

	| node |
	node := header arguments first.
	^ self isMeta
		  ifTrue: [ node receiver name asSymbol ]
		  ifFalse: [ node value asSymbol ]
]

{ #category : 'private' }
FluidDefinition >> elementsOf: aSelector [

	^ parts
		  at: aSelector
		  ifPresent: [ :node | node isDynamicArray ifTrue: [ node statements ] ifFalse: [ { node } ] ]
		  ifAbsent: [ #(  ) ]
]

{ #category : 'testing' }
FluidDefinition >> hasComplexVariables [
	"A complex variable is more than a name, such as #x => ObservableSlot"

	^ #( slots: sharedVariables: ) anySatisfy: [ :selector |
		  (self elementsOf: selector) anySatisfy: [ :node | node isLiteralNode not ] ]
]

{ #category : 'testing' }
FluidDefinition >> isHeaderValid [
	"The header is as in Object << #Foo, Object class << Foo class or Trait << TFoo classTrait"

	(header isMessage and: [ header selector = #'<<' ]) ifFalse: [ ^ false ].
	^ self isMeta
		  ifTrue: [ #( class classTrait ) includes: header arguments first selector ]
		  ifFalse: [ header arguments first isLiteralNode ]
]

{ #category : 'testing' }
FluidDefinition >> isMeta [

	^ header arguments first isMessage
]

{ #category : 'testing' }
FluidDefinition >> isTrait [

	^ self superclassName = #Trait
]

{ #category : 'accessing' }
FluidDefinition >> layoutName [

	^ parts at: #layout: ifPresent: [ :node | node name asSymbol ] ifAbsent: [ #FixedLayout ]
]

{ #category : 'private' }
FluidDefinition >> nameOf: aNode [
	"The name of a variable comes first, as in #x => ObservableSlot default: 1"

	| node |
	node := aNode.
	[ node isMessage or: [ node isCascade ] ] whileTrue: [ node := node receiver ].
	^ (node isLiteralNode ifTrue: [ node value ] ifFalse: [ node name ]) asString
]

{ #category : 'accessing' }
FluidDefinition >> packageName [
	"Nil when the definition does not name a package"

	^ parts at: #package: ifPresent: [ :node | node value asSymbol ] ifAbsent: [ nil ]
]

{ #category : 'initialization' }
FluidDefinition >> readNode: aNode ifNone: aBlock [

	| messages |
	parts := Dictionary new.
	header := aNode.
	messages := aNode isCascade
		            ifTrue: [ aNode messages ]
		            ifFalse: [ { aNode } select: [ :node | node isMessage and: [ node isKeyword ] ] ].
	messages ifNotEmpty: [ header := messages first receiver ].
	self isHeaderValid ifFalse: [ ^ aBlock value ].
	messages do: [ :message |
		message isUnary ifFalse: [ parts at: message selector put: message arguments first ] ]
]

{ #category : 'accessing' }
FluidDefinition >> sharedPoolNames [

	^ (self elementsOf: #sharedPools:) collect: [ :node | self nameOf: node ]
]

{ #category : 'accessing' }
FluidDefinition >> sharedVariableDefinitions [

	^ (self elementsOf: #sharedVariables:) collect: [ :node | node sourceCode ]
]

{ #category : 'accessing' }
FluidDefinition >> sharedVariableNames [

	^ (self elementsOf: #sharedVariables:) collect: [ :node | self nameOf: node ]
]

{ #category : 'accessing' }
FluidDefinition >> slotDefinitions [

	^ (self elementsOf: #slots:) collect: [ :node | node sourceCode ]
]

{ #category : 'accessing' }
FluidDefinition >> slotNames [

	^ (self elementsOf: #slots:) collect: [ :node | self nameOf: node ]
]

{ #category : 'accessing' }
FluidDefinition >> slotsNode [
	"The tree of the slots, or nil when the definition has none"

	^ parts at: #slots: ifAbsent: [ nil ]
]

{ #category : 'accessing' }
FluidDefinition >> superclassName [
	"Nil for a class such as ProtoObject"

	| node |
	node := header receiver.
	^ node isLiteralNode ifFalse: [ node sourceCode asSymbol ]
]

{ #category : 'accessing' }
FluidDefinition >> tagName [

	^ parts at: #tag: ifPresent: [ :node | node value ifNotEmpty: [ :tag | tag asSymbol ] ] ifAbsent: [ nil ]
]

{ #category : 'accessing' }
FluidDefinition >> traitCompositionString [

	| traits |
	traits := self elementsOf: #traits:.
	traits ifEmpty: [ ^ '{}' ].
	^ ' + ' join: (traits collect: [ :node | node sourceCode ])
]
