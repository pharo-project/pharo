"
When loading a class where a Slot is used that is not present in the System, we need to model this slot somehow.

The UndefinedSlot ingores reads and writes (it returns nil). But on access, it checks if the Slot has been loaded and if yes, it rebuilds the class definition.
"
Class {
	#name : 'UndefinedSlot',
	#superclass : 'Slot',
	#instVars : [
		'ast',
		'classIsRebuild',
		'failedClassNames'
	],
	#category : 'Kernel-CodeModel-Variables',
	#package : 'Kernel-CodeModel',
	#tag : 'Variables'
}

{ #category : 'private' }
UndefinedSlot class >> classMessageIn: anExpressionNode [
	"Answer the message #a => MySlot. The parameters are messages, or a cascade, sent to it"

	| node |
	node := anExpressionNode.
	[ node receiver isLiteralNode ] whileFalse: [ node := node receiver ].
	^ node
]

{ #category : 'instance creation' }
UndefinedSlot class >> fromAST: anExpressionNode [
	"The node defines the slot: #a => MySlot, or with parameters: #a => MySlot type: #X"

	^ self named: (self classMessageIn: anExpressionNode) receiver value ast: anExpressionNode
]

{ #category : 'instance creation' }
UndefinedSlot class >> named: aName ast: aSlotClassName [
	^ (self named: aName) ast: aSlotClassName
]

{ #category : 'accessing' }
UndefinedSlot >> ast: aMessageNode [
	classIsRebuild := false.
	ast := aMessageNode
]

{ #category : 'private' }
UndefinedSlot >> checkClassRebuild [
	| environment classNames compiler definition |
	"break the recursion while rebuilding"
	classIsRebuild ifTrue: [ ^ self].
	environment := self definingClass environment.
	(environment hasClassNamed: self slotClassName) ifFalse: [ ^ self ].
	"an installation that failed is only tried again after another class is loaded:
	the environment keeps the same collection of names until then"
	classNames := environment classNames.
	classNames == failedClassNames ifTrue: [ ^ self ].
	"the definition can refer to other classes that are not loaded: the next access tries again"
	compiler := self definingClass compiler
		            isScripting: true;
		            source: self definingClass definitionString;
		            yourself.
	definition := [ nil executeMethod: compiler compileOrFail ]
		              on: Error
		              do: [ ^ self ].
	classIsRebuild := true.
	"we rebuild the class, this triggers instance migration"
	(self installDefinition: definition) ifFalse: [
		failedClassNames := classNames.
		classIsRebuild := false.
		^ self ].
	"recompile all methods that access me to generat code for the loaded definition"
	self usingMethods do: [:each | each recompile]
]

{ #category : 'comparing' }
UndefinedSlot >> hasSameDefinitionAs: otherSlot [
	"My definition is the one that could not be loaded, which I print"

	^ (super hasSameDefinitionAs: otherSlot) and: [ self printString = otherSlot printString ]
]

{ #category : 'private' }
UndefinedSlot >> installDefinition: aClassDefinition [
	"Answer whether the class is installed: a slot can fail to initialize it or its instances.
	An installation that fails, or that starts another one, leaves copies of the class in its superclass"

	| class isInstalled |
	class := self definingClass instanceSide.
	isInstalled := true.
	[ aClassDefinition install ] on: Error do: [ isInstalled := false ].
	class superclass subclasses do: [ :each |
		(each name = class name and: [ each environment == class environment ]) ifTrue: [ class superclass removeSubclass: each ] ].
	class isObsolete ifFalse: [ class superclass addSubclass: class ].
	^ isInstalled
]

{ #category : 'printing' }
UndefinedSlot >> printOn: aStream [
	"we print as the definition that could not be loaded"
	aStream nextPutAll: ast formattedCode
]

{ #category : 'meta-object-protocol' }
UndefinedSlot >> read: anObject [
	"Undeclared slots read nil always, but check if they can repair the class"
	 self checkClassRebuild.
	^ nil
]

{ #category : 'accessing' }
UndefinedSlot >> slotClassName [

	^ (self class classMessageIn: ast) arguments first name
]

{ #category : 'meta-object-protocol' }
UndefinedSlot >> write: aValue to: anObject [
	"Undeclared slots ignore writes, but check if they can repair the class"
	 self checkClassRebuild.
	^ aValue
]
