Class {
	#name : 'ReChangeTest',
	#superclass : 'AbstractEnvironmentTestCase',
	#instVars : [
		'changes',
		'workingEnvironment',
		'changeFactory'
	],
	#category : 'Refactoring-Changes-Tests',
	#package : 'Refactoring-Changes-Tests'
}

{ #category : 'accessing' }
ReChangeTest class >> packageNamesUnderTest [
	^ #('Refactoring-Changes')
]

{ #category : 'mocking' }
ReChangeTest >> changeMockClass [
	^ ReChangeMock
]

{ #category : 'utilities' }
ReChangeTest >> equalityTestFor: aChange [
	self assert: aChange equals: aChange.
	self assert: aChange hash equals: aChange hash.

	self assert: aChange copy equals: aChange.
	self assert: aChange copy hash equals: aChange hash
]

{ #category : 'accessing' }
ReChangeTest >> exampleClasses [
	<sampleInstance>
	^ { "Standard Classes"
		ProtoObject. Object. Class. Metaclass. Behavior. ClassDescription. Dictionary. Trait.

		"Lots of class vars"
		SmalltalkImage
	}
]

{ #category : 'accessing' }
ReChangeTest >> exampleTraits [
    <sampleInstance>
	^ { RBRefactoringTestTrait. TAssertable }
]

{ #category : 'utilities' }
ReChangeTest >> performAndUndoChange: aChange do: aBlock [
	"Perform a change in the system silently, evaluate aBlock and then undo the change again."

	^ self class codeChangeAnnouncer suspendAllWhile: [
		  | undo |
		  undo := aChange execute.
		  aBlock ensure: [ undo execute ] ]
]

{ #category : 'mocking' }
ReChangeTest >> selectionInterval [
	^ 1 to: 0
]

{ #category : 'running' }
ReChangeTest >> setUp [
	super setUp.
	workingEnvironment := Smalltalk globals.
	"In the future we should make sure that the tests can run on a new environment."
	changeFactory := ReChangeManager changeFactory.
	"changeFactory is used in tests too"
	changes := changeFactory compositeRefactoryChangeNamed: 'testing'
]

{ #category : 'utilities' }
ReChangeTest >> stringTestFor: aChange [
	self assert: (aChange name isString and: [ aChange name isNotEmpty ]).
	self assert: (aChange printString isString and: [ aChange printString isNotEmpty ]).
	self assert: (aChange changeString isString and: [ aChange changeString isNotEmpty ]).
	self assert: (aChange displayString isString and: [ aChange displayString isNotEmpty ])
]

{ #category : 'tests' }
ReChangeTest >> testAddClassInstanceVariable [
	| change |
	change := changes addInstanceVariable: 'instVar' to: self class class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class class.
	self assert: change isMeta.
	self assert: change variable equals: 'instVar'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testAddClassInteractively [

	| change |
	change := changeFactory addClassDefinition: [ :aBuilder |
		          aBuilder
			          superclass: AbstractEnvironmentTestCase;
			          name: self class name;
			          slots: { #instVar };
			          sharedVariables: { #ClassVar };
			          sharedPools: #(PoolDict);
			          tag: self class packageTag name;
			          package: self class package name ].
	self assert: change superclassName equals: self class superclass name.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change instanceVariableNames size equals: 1.
	self assert: change instanceVariableNames first equals: #instVar.
	self assert: change classVariableNames size equals: 1.
	self assert: change classVariableNames first equals: #ClassVar.
	self assert: change sharedPoolNames size equals: 1.
	self assert: change sharedPoolNames first equals: #PoolDict.
	self assert: change package equals: self class package name.
	self assert: change tag equals: self class packageTag name.
	self universalTestFor: change
]

{ #category : 'tests - pattern' }
ReChangeTest >> testAddClassPattern [
	"Make sure that all class definitions can be parsed."

	self exampleClasses do: [ :class |
		(class isObsolete or: [ class superclass isNotNil and: [ class superclass isObsolete ] ]) ifFalse: [
			| change |
			change := changes defineClass: [ :aBuilder | aBuilder fillFor: class ].
			self assert: (change isKindOf: ReAddClassChange).
			self assert: change changeClassName equals: class name.

			class superclass
				ifNil: [ self assert: change definitionClass equals: ProtoObject ]
				ifNotNil: [ self assert: change definitionClass equals: class superclass ].

			self assert: change instanceVariableNames equals: class instVarNames asArray.
			self assert: change classVariableNames asSet equals: class classVarNames asSet.
			self assert: change classInstanceVariableNames equals: class class instVarNames.
			self assert: change sharedPoolNames equals: class sharedPoolNames asArray.
			self assert: change package equals: class package name.
			self assert: change tag equals: class packageTag name.
			self universalTestFor: change ] ]
]

{ #category : 'tests' }
ReChangeTest >> testAddClassVariable [

	| change |
	change := changes addClassVariable: 'SharedVarTheta' to: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change variable equals: 'SharedVarTheta'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testAddInstanceVariable [

	| change |
	change := changes addInstanceVariable: 'instVar' to: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change variable equals: 'instVar'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testAddMethodChangeParseTreeScopesVariablesToChangeClass [

	| change elements metaChange metaElements missingClassChange |
	change := ReAddMethodChange
		compile: 'accessMock ^ { instVar. SharedVar }'
		in: self changeMockClass.
	self assert: change parseTree methodClass equals: self changeMockClass.
	elements := change parseTree body statements first value statements.
	self assert: elements first variable isInstanceVariable.
	self assert: elements second variable isClassVariable.

	metaChange := ReAddMethodChange
		compile: 'accessMeta ^ { classInstVar. SharedVar }'
		in: self changeMockClass class.
	self assert: metaChange parseTree methodClass equals: self changeMockClass class.
	metaElements := metaChange parseTree body statements first value statements.
	self assert: metaElements first variable isInstanceVariable.
	self assert: metaElements second variable isClassVariable.

	missingClassChange := change
		renameChangesForClass: self changeMockClass name
		to: #NonExistentFutureClassForParseTreeTest.
	self assert: missingClassChange parseTree isMethod
]

{ #category : 'tests' }
ReChangeTest >> testAddPool [

	| change |
	change := changes addPool: 'SharedPool' to: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change variable equals: 'SharedPool'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testAddSlot [

	| change |
	change := changes addSlot: (ReChangeMockSlot named: #foo tag: 5) to: self class.
	self assert: change changeClass equals: self class.
	self assert: change variable equals: 'foo'.
	self assert: change slot tag equals: 5.
	self assert: change printString equals: self class name , ' addSlot: (#foo => ReChangeMockSlot)'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testAddSlotEquality [

	| change |
	change := changes addSlot: (ReChangeMockSlot named: #foo tag: 5) to: self class.
	self assert: (changes addSlot: (ReChangeMockSlot named: #foo tag: 5) to: self class) equals: change.
	self assert: (changes addSlot: (ReChangeMockSlot named: #foo tag: 5) to: self class) hash equals: change hash.
	self deny: (changes addSlot: (ReChangeMockSlot named: #foo tag: 6) to: self class) equals: change.
	self deny: (changes addInstanceVariable: 'foo' to: self class) equals: change.
	self deny: change equals: (changes addInstanceVariable: 'foo' to: self class)
]

{ #category : 'tests - pattern' }
ReChangeTest >> testAddTraitPattern [
	"Make sure that all trait definitions can be parsed."

	self exampleTraits do: [ :trait |
		| change |
		change := changes defineClass: [ :aBuilder | aBuilder fillFor: trait ].
		self assert: change changeClassName equals: trait name.
		self assert: change package equals: trait package name.
		self assert: change tag equals: (trait packageTag isRoot
				 ifTrue: [ nil ]
				 ifFalse: [ trait packageTag name ]).
		self universalTestFor: change ]
]

{ #category : 'tests' }
ReChangeTest >> testChangeFactoryCreatesProtocolAndRepackageChanges [

	| factory addProtocol removeProtocol methodProtocol repackage composite |
	factory := ReChangeFactory instance.
	addProtocol := factory addProtocolNamed: 'testing' in: self changeMockClass.
	removeProtocol := factory removeProtocolNamed: 'testing' in: self changeMockClass.
	methodProtocol := factory selector: #foo in: self changeMockClass classified: 'testing'.
	repackage := factory repackage: self changeMockClass in: 'TestPackage' tag: 'Tag'.

	self assert: addProtocol class equals: ReAddProtocolChange.
	self assert: removeProtocol class equals: ReRemoveProtocolChange.
	self assert: methodProtocol class equals: ReMethodProtocolChange.
	self assert: repackage class equals: ReClassRepackagingChange.

	composite := factory compositeRefactoryChange.
	self assert: (composite addProtocolNamed: 'testing' in: self changeMockClass) class equals: ReAddProtocolChange.
	self assert: (composite removeProtocolNamed: 'testing' in: self changeMockClass) class equals: ReRemoveProtocolChange.
	self assert: (composite selector: #foo in: self changeMockClass classified: 'testing') class equals: ReMethodProtocolChange.
	self assert: (composite repackage: self changeMockClass in: 'TestPackage' tag: 'Tag') class equals: ReClassRepackagingChange
]

{ #category : 'tests' }
ReChangeTest >> testComment [

	| change |
	change := changes comment: 'Some Comment' in: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change comment equals: 'Some Comment'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testCompileInClass [
	"note that this compile does not modify the class because the change is not performed"
	| change |
	change := changes compile: 'setUp' in: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change selector equals: #setUp.
	self assert: change source equals: 'setUp'.
	self assert: change protocol equals: #running.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testCompileInClassified [
	"note that this compile does not modify the class because the change is not performed"
	| change |
	change := changes compile: 'setUp' in: self class classified: #accessing.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change selector equals: #setUp.
	self assert: change source equals: 'setUp'.
	self assert: change protocol equals: #accessing.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testCompileInInteractively [
	"note that this compile does not modify the class because the change is not performed"
	
	| change |
	change := changeFactory addMethodSource: 'setUp' in: self class classified: #running.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change selector equals: #setUp.
	self assert: change source equals: 'setUp'.
	self assert: change protocol equals: #running.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testCompileInMetaclass [
	"note that this compile does not modify the class because the change is not performed"
	
	| change |
	change := changes compile: 'new' in: self class class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class class.
	self assert: change isMeta.
	self assert: change selector equals: #new.
	self assert: change source equals: 'new'.
	self assert: change protocol equals: Protocol unclassified.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testComposite [
	"note that this compile does not modify the class because the change is not performed"
	
	changes
		compile: 'method ^ 1' in: self class classified: #utilities;
		compile: 'method ^ 2' in: self class class classified: #utilities.
	self assert: changes changesSize equals: 2.
	self assert: changes problemCount equals: 2.
	self assert: (changes changeForClass: self class name selector: #method) isNotNil.
	self assert: (changes changeForMetaclass: self class name selector: #method) isNotNil.
	self universalTestFor: changes
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveClass [

	| change |
	change := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          package: self class package name ].
	self performAndUndoChange: change do: [
		self assert: (workingEnvironment hasClassNamed: change changeClassName).
		self assert: change definedClass name equals: change changeClassName.
		self assert: change definedClass isBehavior ].
	self deny: (workingEnvironment hasClassNamed: change changeClassName).
	self assert: change definedClass isObsolete
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveClassInstanceVariable [

	| change |
	change := changes addInstanceVariable: 'foo' to: self changeMockClass class.
	self performAndUndoChange: change do: [ self assert: (change changeClass instVarNames includes: #foo) ].
	self deny: (change changeClass instVarNames includes: #foo)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveClassInteractively [

	| change |
	change := changeFactory addClassDefinition: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          package: self class package name ].
	self performAndUndoChange: change do: [
		self assert: (workingEnvironment hasClassNamed: change changeClassName).
		self assert: change definedClass name equals: change changeClassName.
		self assert: change definedClass isBehavior ].
	self deny: (workingEnvironment hasClassNamed: change changeClassName).
	self assert: change definedClass isObsolete
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveClassMethod [

	| change |
	change := changes compile: 'method ^ 1' in: self changeMockClass class classified: #utilities.
	self performAndUndoChange: change do: [ self assert: (self changeMockClass respondsTo: #method) ].
	self deny: (self changeMockClass respondsTo: #method).
	self assert: change definedSelector equals: #method
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveClassVariable [

	| change |
	change := changes addClassVariable: 'Foo' to: self changeMockClass.
	self performAndUndoChange: change do: [ self assert: (change changeClass classVarNames includes: #Foo) ].
	self deny: (change changeClass classVarNames includes: #Foo)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveInstanceVariable [

	| change |
	change := changes addInstanceVariable: 'foo' to: self changeMockClass.
	self performAndUndoChange: change do: [ self assert: (change changeClass instVarNames includes: #foo) ].
	self deny: (change changeClass instVarNames includes: #foo)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveMethod [
	| change |
	change := changes compile: 'method ^ 1' in: self changeMockClass classified: #utilities.
	self performAndUndoChange: change do: [ self assert: (self changeMockClass canUnderstand: #method) ].
	self deny: (self changeMockClass canUnderstand: #method).
	self assert: change definedSelector equals: #method
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformAddRemoveMethodInteractively [

	| change |
	change := changeFactory addMethodSource: 'method ^ 1' in: self changeMockClass classified: #utilities.
	self performAndUndoChange: change do: [ self assert: (self changeMockClass canUnderstand: #method) ].
	self deny: (self changeMockClass canUnderstand: #method).
	self assert: change definedSelector equals: #method
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformChangeClass [

	| change |
	change := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: self class;
			          name: self changeMockClass name;
			          package: self class package name ].
	self performAndUndoChange: change do: [
		self assert: change changeClass superclass equals: self class.
		self assertEmpty: change changeClass instVarNames.
		self assertEmpty: change changeClass classVarNames ].
	self assert: change changeClass superclass equals: ReChange.
	self denyEmpty: change changeClass instVarNames.
	self denyEmpty: change changeClass classVarNames.
	self assert: change definedClass equals: self changeMockClass
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformChangeClassInstanceVariables [

	| change |
	change := changes defineClass: [ :aBuilder |
		          aBuilder
			          fillFor: self changeMockClass;
			          classSlots: {  } ].
	self performAndUndoChange: change do: [ self assertEmpty: change changeClass class instVarNames ].
	self denyEmpty: change changeClass class instVarNames.
	self assert: change definedClass equals: self changeMockClass
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformChangeComment [

	| change comment |
	change := changes comment: 'Some Comment' in: self changeMockClass.
	comment := change changeClass comment.
	self performAndUndoChange: change do: [ self assert: change changeClass comment equals: 'Some Comment' ].
	self assert: change changeClass comment equals: comment
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformChangeMethod [

	| change source |
	change := changes compile: 'one ^ 2' in: self changeMockClass.
	source := (change changeClass >> #one) sourceCode.
	self performAndUndoChange: change do: [ self assert: (change changeClass >> #one) sourceCode equals: 'one ^ 2' ].
	self assert: (ReChangeMock >> #one) sourceCode equals: 'one

	^ 1'.
	self assert: (change changeClass >> #one) sourceCode equals: source
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformCompositeChange [
	changes
		compile: 'method1 ^ 1' in: self changeMockClass;
		compile: 'method2 ^ 2' in: self changeMockClass.
	self performAndUndoChange: changes do: [
		self assert: (self changeMockClass canUnderstand: #method1).
		self assert: (self changeMockClass canUnderstand: #method2) ].
	self deny: (self changeMockClass canUnderstand: #method1).
	self deny: (self changeMockClass canUnderstand: #method2)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRemoveTypedClassInstanceVariable [

	| define |
	define := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          classSlots: { (ReChangeMockSlot named: #slot1 tag: 5) };
			          package: self class package name ].
	self performAndUndoChange: define do: [
		| remove |
		remove := changes removeInstanceVariable: 'slot1' from: define definedClass class.
		self performAndUndoChange: remove do: [ self deny: (define definedClass class hasSlotNamed: #slot1) ].
		self assert: (define definedClass class slotNamed: #slot1) class equals: ReChangeMockSlot.
		self assert: (define definedClass class slotNamed: #slot1) tag equals: 5 ]
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRemoveTypedInstanceVariable [

	| define |
	define := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          slots: { (ReChangeMockSlot named: #slot1 tag: 5) };
			          package: self class package name ].
	self performAndUndoChange: define do: [
		| remove |
		remove := changes removeInstanceVariable: 'slot1' from: define definedClass.
		self performAndUndoChange: remove do: [ self deny: (define definedClass hasSlotNamed: #slot1) ].
		self assert: (define definedClass slotNamed: #slot1) class equals: ReChangeMockSlot.
		self assert: (define definedClass slotNamed: #slot1) tag equals: 5 ]
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameClass [

	| change |
	change := changes 
		renameClass: self changeMockClass 
		to: self changeMockClass name , 'Plus'.
	self performAndUndoChange: change do: [
		self deny: (workingEnvironment hasClassNamed: change oldName).
		self assert: (workingEnvironment hasClassNamed: change newName) ].
	self assert: (workingEnvironment hasClassNamed: change oldName).
	self deny: (workingEnvironment hasClassNamed: change newName)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameClassInstanceVariable [

	| change |
	change := changes renameInstanceVariable: 'classInstVar' 
		to: 'classInstVarPlus' in: self changeMockClass class.
	self performAndUndoChange: change do: [
		self deny: (change changeClass instVarNames includes: change oldName asSymbol).
		self assert: (change changeClass instVarNames includes: change newName asSymbol) ].
	self assert: (change changeClass instVarNames includes: change oldName asSymbol).
	self deny: (change changeClass instVarNames includes: change newName asSymbol)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameClassVariable [
	
	| change |
	change := changes 
		renameClassVariable: 'SharedVar' 
		to: 'SharedVarPlus' 
		in: self changeMockClass.
	self performAndUndoChange: change do: [
		self deny: (change changeClass classVarNames includes: change oldName asSymbol).
		self assert: (change changeClass classVarNames includes: change newName asSymbol) ].
	self assert: (change changeClass classVarNames includes: change oldName asSymbol).
	self deny: (change changeClass classVarNames includes: change newName asSymbol)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameClassVariableKeepsItsKind [

	| define |
	define := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          sharedVariables: { (ReChangeMockClassVariable named: #Shared1 tag: 5) };
			          package: self class package name ].
	self performAndUndoChange: define do: [
		| rename |
		rename := changes renameClassVariable: 'Shared1' to: 'Shared2' in: define definedClass.
		self performAndUndoChange: rename do: [
			self assert: (define definedClass classVariableNamed: #Shared2) class equals: ReChangeMockClassVariable.
			self assert: (define definedClass classVariableNamed: #Shared2) tag equals: 5 ].
		self assert: (define definedClass classVariableNamed: #Shared1) class equals: ReChangeMockClassVariable ]
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameInstanceVariable [
	| change |
	change := changes renameInstanceVariable: 'instVar' to: 'instVarPlus' in: self changeMockClass.
	self performAndUndoChange: change do: [
		self deny: (change changeClass instVarNames includes: change oldName asSymbol).
		self assert: (change changeClass instVarNames includes: change newName asSymbol) ].
	self assert: (change changeClass instVarNames includes: change oldName asSymbol).
	self deny: (change changeClass instVarNames includes: change newName asSymbol)
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameTypedClassInstanceVariable [

	| define |
	define := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          classSlots: { (ReChangeMockSlot named: #slot1 tag: 5) };
			          package: self class package name ].
	self performAndUndoChange: define do: [
		| rename |
		rename := changes renameInstanceVariable: 'slot1' to: 'slot2' in: define definedClass class.
		self performAndUndoChange: rename do: [
			self assert: (define definedClass class slotNamed: #slot2) class equals: ReChangeMockSlot.
			self assert: (define definedClass class slotNamed: #slot2) tag equals: 5 ].
		self assert: (define definedClass class slotNamed: #slot1) class equals: ReChangeMockSlot ]
]

{ #category : 'tests - perform' }
ReChangeTest >> testPerformRenameTypedInstanceVariable [

	| define |
	define := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          slots: { (ReChangeMockSlot named: #slot1 tag: 5) };
			          package: self class package name ].
	self performAndUndoChange: define do: [
		| rename |
		rename := changes renameInstanceVariable: 'slot1' to: 'slot2' in: define definedClass.
		self performAndUndoChange: rename do: [
			self assert: (define definedClass slotNamed: #slot2) class equals: ReChangeMockSlot.
			self assert: (define definedClass slotNamed: #slot2) tag equals: 5 ].
		self assert: (define definedClass slotNamed: #slot1) class equals: ReChangeMockSlot ]

]

{ #category : 'tests' }
ReChangeTest >> testRemoveClass [

	| change |
	change := changes removeClass: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRemoveClassInstanceVariable [

	| change |
	change := changes removeInstanceVariable: 'instVar' from: self class class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class class.
	self assert: change isMeta.
	self assert: change variable equals: 'instVar'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRemoveClassNamed [

	| change |
	change := changes removeClassNamed: self class name.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRemoveClassVariable [

	| change |
	change := changes removeClassVariable: 'SharedVar' from: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change variable equals: 'SharedVar'.
	self universalTestFor: change
]

{ #category : 'tests - perform' }
ReChangeTest >> testRemoveInheritedInstanceVariableUndoesByName [
	"Only the class that defines a slot gives it to the undo"

	| define |
	define := changes defineClass: [ :aBuilder |
		          aBuilder
			          superclass: Object;
			          name: self changeMockClass name , 'Temporary';
			          slots: { (ReChangeMockSlot named: #slot1 tag: 5) };
			          package: self class package name ].
	self performAndUndoChange: define do: [
		| subclass |
		subclass := changes defineClass: [ :aBuilder |
			            aBuilder
				            superclass: define definedClass;
				            name: self changeMockClass name , 'TemporarySubclass';
				            package: self class package name ].
		self
			performAndUndoChange: subclass
			do: [ self assert: (changes removeInstanceVariable: 'slot1' from: subclass definedClass) asUndoOperation slot isNil ] ]
]

{ #category : 'tests' }
ReChangeTest >> testRemoveInstanceVariable [

	| change |
	change := changes removeInstanceVariable: 'instVar' from: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change variable equals: 'instVar'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRemoveMethod [

	| change |
	change := changes removeMethod: #setUp from: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change selector equals: #setUp.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRemovePlainInstanceVariableUndoesByName [

	self
		assert: (changes removeInstanceVariable: 'changes' from: self class) asUndoOperation
		equals: (changes addInstanceVariable: 'changes' to: self class)
]

{ #category : 'tests' }
ReChangeTest >> testRemovePool [

	| change |
	change := changes removePool: 'SharedPool' from: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change changeClass equals: self class.
	self assert: change isMeta not.
	self assert: change variable equals: 'SharedPool'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRenameClass [

	| change |
	change := changes renameClass: self class to: self class name , 'Plus'.
	self assert: change oldName equals: self class name.
	self assert: change newName equals: (self class name , 'Plus').
	self assert: change changeClass equals: self class.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRenameClassInstanceVariable [

	| change |
	change := changes renameInstanceVariable: 'instVar1' to: 'instVar2' in: self class class.
	self assert: change changeClassName equals: self class name.
	self assert: change oldName equals: 'instVar1'.
	self assert: change newName equals: 'instVar2'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRenameClassVariable [

	| change |
	change := changes renameClassVariable: 'SharedVar1' to: 'SharedVar2' in: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change oldName equals: 'SharedVar1'.
	self assert: change newName equals: 'SharedVar2'.
	self universalTestFor: change
]

{ #category : 'tests' }
ReChangeTest >> testRenameInstanceVariable [

	| change |
	change := changes renameInstanceVariable: 'instVar1' to: 'instVar2' in: self class.
	self assert: change changeClassName equals: self class name.
	self assert: change oldName equals: 'instVar1'.
	self assert: change newName equals: 'instVar2'.
	self universalTestFor: change
]

{ #category : 'mocking' }
ReChangeTest >> text [
	"for #testPerformAddRemoveMethodInteractively"
	^'method ^1'
]

{ #category : 'utilities' }
ReChangeTest >> undoTestFor: aChange [
	| undo |
	undo := aChange asUndoOperation.
	self assert: (undo isKindOf: ReChange)
]

{ #category : 'utilities' }
ReChangeTest >> universalTestFor: aChange [
	self equalityTestFor: aChange.
	self stringTestFor: aChange.
	(aChange isKindOf: ReClassChange)
		ifTrue: [ self undoTestFor: aChange ]
]
