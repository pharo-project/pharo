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
	"Answer the value of the block when the string is not a fluid definition followed by install, or needs an evaluation to be understood"

	| tree definition |
	tree := OCParser parseExpression: aString onError: [ ^ aBlock value ].
	(tree isMessage and: [ tree selector = #install ]) ifFalse: [ ^ aBlock value ].
	definition := self new
		              readNode: tree receiver;
		              yourself.
	^ definition isValid
		  ifTrue: [ definition ]
		  ifFalse: [ aBlock value ]
]

{ #category : 'testing' }
FluidDefinition >> areSharedPoolsValid [

	^ (self elementsOf: #sharedPools:) allSatisfy: [ :node | node isVariable or: [ self isString: node ] ]
]

{ #category : 'testing' }
FluidDefinition >> areVariablesValid [
	"The variables are in an array, and the name of each one can be read"

	^ #( slots: sharedVariables: ) allSatisfy: [ :selector |
		  (parts at: selector ifPresent: [ :node | node isDynamicArray or: [ node isLiteralArray ] ] ifAbsent: [ true ]) and: [
			  (self elementsOf: selector) allSatisfy: [ :node | self isString: (self nameNodeOf: node) ] ] ]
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
FluidDefinition >> definitionsOf: aSelector [

	^ (self elementsOf: aSelector) collect: [ :node |
		  node isLiteralNode
			  ifTrue: [ (self nameOf: node) asSymbol printString ]
			  ifFalse: [ node sourceCode ] ]
]

{ #category : 'private' }
FluidDefinition >> elementsOf: aSelector [

	^ parts
		  at: aSelector
		  ifPresent: [ :node |
			  node isDynamicArray
				  ifTrue: [ node statements ]
				  ifFalse: [
					  node isLiteralArray
						  ifTrue: [ node contents ]
						  ifFalse: [ { node } ] ] ]
		  ifAbsent: [ #(  ) ]
]

{ #category : 'testing' }
FluidDefinition >> hasComplexVariables [
	"A complex variable is more than a name, such as #x => ObservableSlot"

	^ #( slots: sharedVariables: ) anySatisfy: [ :selector |
		  (self elementsOf: selector) anySatisfy: [ :node | node isLiteralNode not ] ]
]

{ #category : 'testing' }
FluidDefinition >> isClass: aNode [

	^ aNode isVariable and: [ aNode name isValidGlobalName ]
]

{ #category : 'testing' }
FluidDefinition >> isClassSide: aNode [

	^ aNode isMessage and: [ (#( class classTrait ) includes: aNode selector) and: [ self isClass: aNode receiver ] ]
]

{ #category : 'testing' }
FluidDefinition >> isHeaderValid [
	"The header is as in Object << #Foo, Object class << Foo class or Trait << TFoo classTrait. Extension << #Foo adds to a class and does not define it"

	| subject superclass |
	(header isMessage and: [ header selector = #'<<' ]) ifFalse: [ ^ false ].
	subject := header arguments first.
	superclass := header receiver.
	self isMeta ifTrue: [ ^ (self isClassSide: subject) and: [ (self isClass: superclass) or: [ self isClassSide: superclass ] ] ].
	^ (self isString: subject) and: [
		  subject value isValidGlobalName and: [
			  (self isNil: superclass) or: [ (self isClass: superclass) and: [ superclass name ~= 'Extension' ] ] ] ]
]

{ #category : 'testing' }
FluidDefinition >> isLayoutValid [

	^ parts at: #layout: ifPresent: [ :node | node isVariable ] ifAbsent: [ true ]
]

{ #category : 'testing' }
FluidDefinition >> isMeta [

	^ header arguments first isMessage
]

{ #category : 'testing' }
FluidDefinition >> isNil: aNode [

	^ aNode isLiteralNode and: [ aNode value isNil ]
]

{ #category : 'testing' }
FluidDefinition >> isPackageValid [

	^ #( tag: package: ) allSatisfy: [ :selector |
		  parts at: selector ifPresent: [ :node | (self isNil: node) or: [ self isString: node ] ] ifAbsent: [ true ] ]
]

{ #category : 'testing' }
FluidDefinition >> isString: aNode [
	"True also for a symbol"

	^ aNode isLiteralNode and: [ aNode value isString ]
]

{ #category : 'testing' }
FluidDefinition >> isTrait [

	^ self superclassName = #Trait
]

{ #category : 'testing' }
FluidDefinition >> isValid [
	"True when every part can be understood without an evaluation"

	^ self isHeaderValid and: [
		  self areVariablesValid and: [ self areSharedPoolsValid and: [ self isLayoutValid and: [ self isPackageValid ] ] ] ]
]

{ #category : 'accessing' }
FluidDefinition >> layoutName [

	^ parts at: #layout: ifPresent: [ :node | node name asSymbol ] ifAbsent: [ #FixedLayout ]
]

{ #category : 'private' }
FluidDefinition >> nameNodeOf: aNode [
	"The name of a variable comes first, as in #x => ObservableSlot default: 1, or follows named: as in ObservableSlot named: #x"

	| node |
	node := aNode.
	[ node isMessage or: [ node isCascade ] ] whileTrue: [
		node := (node isMessage and: [ node selector = #named: ])
			        ifTrue: [ node arguments first ]
			        ifFalse: [ node receiver ] ].
	^ node
]

{ #category : 'private' }
FluidDefinition >> nameOf: aNode [

	| node |
	node := self nameNodeOf: aNode.
	^ (node isLiteralNode
		   ifTrue: [ node value ]
		   ifFalse: [ node name ]) asString
]

{ #category : 'accessing' }
FluidDefinition >> packageName [
	"Nil when the definition does not name a package"

	^ self symbolAt: #package:
]

{ #category : 'initialization' }
FluidDefinition >> readNode: aNode [

	| messages |
	parts := Dictionary new.
	header := aNode.
	messages := aNode isCascade
		            ifTrue: [ aNode messages ]
		            ifFalse: [ { aNode } select: [ :node | node isMessage and: [ node isKeyword ] ] ].
	messages ifNotEmpty: [ header := messages first receiver ].
	messages do: [ :message | message isUnary ifFalse: [ parts at: message selector put: message arguments first ] ]
]

{ #category : 'accessing' }
FluidDefinition >> sharedPoolNames [
	"The pools are in an array, or in one string with spaces between the names"

	^ (self elementsOf: #sharedPools:) flatCollect: [ :node | (self nameOf: node) substrings ]
]

{ #category : 'accessing' }
FluidDefinition >> sharedVariableDefinitions [

	^ self definitionsOf: #sharedVariables:
]

{ #category : 'accessing' }
FluidDefinition >> sharedVariableNames [

	^ (self elementsOf: #sharedVariables:) collect: [ :node | self nameOf: node ]
]

{ #category : 'accessing' }
FluidDefinition >> slotDefinitions [

	^ self definitionsOf: #slots:
]

{ #category : 'accessing' }
FluidDefinition >> slotNames [

	^ (self elementsOf: #slots:) collect: [ :node | self nameOf: node ]
]

{ #category : 'accessing' }
FluidDefinition >> superclassName [
	"Nil for a class such as ProtoObject"

	| node |
	node := header receiver.
	^ node isLiteralNode ifFalse: [ node sourceCode asSymbol ]
]

{ #category : 'private' }
FluidDefinition >> symbolAt: aSelector [

	^ parts
		  at: aSelector
		  ifPresent: [ :node | node value ifNotNil: [ :string | string ifNotEmpty: [ string asSymbol ] ] ]
		  ifAbsent: [ nil ]
]

{ #category : 'accessing' }
FluidDefinition >> tagName [

	^ self symbolAt: #tag:
]

{ #category : 'accessing' }
FluidDefinition >> traitCompositionString [

	| traits |
	traits := self elementsOf: #traits:.
	traits ifEmpty: [ ^ '{}' ].
	^ ' + ' join: (traits collect: [ :node | node sourceCode ])
]
