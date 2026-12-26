"
SUnit tests for method definitions
"
Class {
	#name : 'RGMethodDefinitionTest',
	#superclass : 'TestCase',
	#category : 'Ring-Definitions-Core-Tests-Base',
	#package : 'Ring-Definitions-Core-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
RGMethodDefinitionTest >> runCase [

	self class codeChangeAnnouncer suspendAllWhile: [ super runCase ]
]

{ #category : 'running' }
RGMethodDefinitionTest >> tearDown [

	(self class includesSelector: #foo)
		ifTrue: [ self class removeSelectorSilently: #foo ].

	self class removeProtocol: 'test'.
	super tearDown
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testASTExistingMethod [
	"accessing ring methods ast from active method"

	| method |
	method := (RGMethodDefinition class >> #class:selector:) asRingDefinition.
	self assert: method isActive.
	self assert: method ast equals: method compiledMethod ast
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testASTNonExistingMethodWithNoSource [
	"accessing ring methods ast for passive ring definition with no source"

	| newMethod newClass |
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #foo) parent: newClass.
	self assert: newMethod isPassive.
	self assert: newMethod ast isNil
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testASTNonExistingMethodWithSource [
	"accessing ring methods ast for passive ring definition created with source"

	| newMethod newClass source |
	source := 'foo
   ^ self'.
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #foo) parent: newClass.
	newMethod sourceCode: source.
	self assert: newMethod isPassive.
	self assert: newMethod ast equals: (OCParser parseMethod: source)
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testArgumentNamesExistingMethod [
	"accessing ring methods arguments from active method"

	| method |
	method := (RGMethodDefinition class >> #class:selector:) asRingDefinition.
	self assert: method isActive.
	self assertCollection: method argumentNames  hasSameElements: #(#aRGBehaviorDefinition #aString)
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testArgumentNamesNonExistingMethodWithNoSource [
	"accessing ring methods arguments for passive ring definition created with source"

	| newMethod newClass |
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #foo:) parent: newClass.
	self assert: newMethod isPassive.
	self assert: newMethod argumentNames isNil
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testArgumentNamesNonExistingMethodWithSource [
	"accessing ring methods arguments for passive ring definition created with source"

	| newMethod newClass source |
	source := 'class: aClass selector: aSelector
              "new passive method"'.
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #class:selector:) parent: newClass.
	newMethod sourceCode: source.
	self assert: newMethod isPassive.
	self assertCollection: newMethod argumentNames hasSameElements: #( #aClass #aSelector)
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testAsActive [
	| newMethod |
	RGMethodDefinitionTest compileSilently: 'foo	^ ''first version''' classified: 'test'.
	newMethod := (RGMethodDefinitionTest >> #foo) asActiveRingDefinition.
	self assert: newMethod isActive.
	self assert: newMethod sourcePointer isNotNil.
	self assert: newMethod sourceCode equals: newMethod compiledMethod sourceCode.

	RGMethodDefinitionTest compileSilently: 'foo	^ ''second version''' classified: 'test'.
	self assert: newMethod sourceCode equals: newMethod compiledMethod sourceCode.

	newMethod := (Class >> #asRingDefinition) asActiveRingDefinition.
	newMethod fromActiveToPassive.
	self assert: newMethod isPassive.
	self assert: newMethod sourceCode equals: (Class >> #asRingDefinition) sourceCode.
	newMethod sourceCode: 'asRingDefinition   ^true'.
	self assert: newMethod sourceCode ~= (Class >> #asRingDefinition) sourceCode.

	newMethod := (Class >> #asRingDefinition) asActiveRingDefinition.
	newMethod fromActiveToHistorical.
	self assert: newMethod isHistorical.
	self assert: newMethod sourcePointer isNotNil
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testAsFullMethodDefinition [
	| rgMethod |
	rgMethod := (Class >> #asRingDefinition) asRingDefinition.
	self assert: rgMethod parent isNil.
	self assert: rgMethod package isNil.

	"retrieves package information from protocol name (class extension)"
	rgMethod := Class asFullRingDefinition methodNamed: #asRingDefinition.
	self assert: rgMethod parent isNotNil.
	self assert: rgMethod parentName equals: #Class.
	self assert: rgMethod parent methods size equals: Class methods size.
	self assert: rgMethod parent package name equals: #'Kernel-CodeModel'.
	self assert: rgMethod package isNotNil.
	self assert: rgMethod package name equals: #'Ring-Definitions-Core'.

	"retrieves package information from class package name "
	rgMethod := Class asFullRingDefinition methodNamed: #name.
	self assert: rgMethod parent isNotNil.
	self assert: rgMethod parentName equals: #Class.
	self assert: rgMethod parent methods size equals: Class methods size.
	self assert: rgMethod parent package name equals: #'Kernel-CodeModel'.
	self assert: rgMethod package isNotNil.
	self assert: rgMethod package name equals: #'Kernel-CodeModel'
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testAsHistorical [
	| firstVersion secondVersion |
	RGMethodDefinitionTest compileSilently: 'foo	^ ''first version''' classified: 'test'.
	firstVersion := (RGMethodDefinitionTest >> #foo) asHistoricalRingDefinition.
	self assert: firstVersion isHistorical.
	self assert: firstVersion sourceCode equals: firstVersion compiledMethod sourceCode.
	self assert: firstVersion stamp equals: firstVersion compiledMethod timeStamp.

	RGMethodDefinitionTest compileSilently: 'foo	^ ''second version''' classified: 'test'.
	secondVersion := (RGMethodDefinitionTest >> #foo) asHistoricalRingDefinition.
	self assert: secondVersion isHistorical.
	self assert: secondVersion sourceCode equals: secondVersion compiledMethod sourceCode.
	self assert: secondVersion stamp equals: secondVersion compiledMethod timeStamp.

	self deny: firstVersion sourcePointer equals: secondVersion sourcePointer.
	self deny: firstVersion sourceCode equals: secondVersion sourceCode
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testAsMethodDefinition [
	| newMethod |
	newMethod := (OrderedCollection >> #size) asRingDefinition.

	self assert: newMethod isRingObject.
	self assert: newMethod parent isNil.
	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #size.
	self assert: newMethod protocol isNotNil.
	self assert: newMethod stamp isNotNil
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testAsMethodDefinition2 [
	| newMethod |
	newMethod := (Object >> #printOn:) asRingDefinition.
	self assert: newMethod protocol equals: #printing.

	newMethod := (TCloneTest >> #testCopyEmpty) asRingDefinition.
	self assert: newMethod protocol equals: #'tests - copy - clone'.

	newMethod := (ArrayTest >> #testCopyEmpty) asRingDefinition.
	self assert: newMethod protocol equals: #'tests - copy - clone'
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testAsPassive [
	| newMethod |
	RGMethodDefinitionTest compileSilently: 'foo	^ ''first version''' classified: 'test'.
	newMethod := (RGMethodDefinitionTest >> #foo) asPassiveRingDefinition.
	self assert: newMethod isPassive.
	self assert: newMethod sourceCode equals: newMethod compiledMethod sourceCode.

	RGMethodDefinitionTest compileSilently: 'foo	^ ''second version''' classified: 'test'.
	self assert: newMethod sourceCode equals: 'foo	^ ''first version'''.
	self assert: newMethod compiledMethod sourceCode equals: 'foo	^ ''second version'''
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testClassNameSelectorIsMeta [
	| rg |
	rg := RGMethodDefinition className: 'Point' selector: #x isMeta: false.
	self assert: rg parentName equals: #Point.
	self assert: (rg parent isKindOf: RGClassDefinition).
	self assert: rg selector equals: #x.
	self assert: rg isMeta not
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testCreatingMethodsWithoutFactory [
	| newMethod newClass |
	newMethod := RGMethodDefinition realClass: OrderedCollection selector: 'size'.
	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #size.
	self assert: newMethod protocol isNotNil.
	self assert: newMethod sourceCode isNotEmpty.
	self assert: newMethod stamp isNotNil.

	newClass := RGClassDefinition named: #OrderedCollection.
	newMethod := RGMethodDefinition class: newClass selector: 'size'.
	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #size.
	self assert: newMethod protocol isNil.
	self assert: newMethod sourceCode isNil.
	self assert: newMethod stamp isNil.

	newMethod := RGMethodDefinition realClass: OrderedCollection classSide selector: #arrayType.
	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #arrayType.
	self assert: newMethod protocol isNotNil.
	self assert: newMethod sourceCode isNotEmpty.
	self assert: newMethod stamp isNotNil
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testDifferentObjectButSameMethodInSet [
	| s rgmethod rgmethod2 |
	s := Set new.
	rgmethod := (OrderedCollection >> #size) asRingDefinition.
	s add: rgmethod.
	rgmethod2 := (OrderedCollection >> #size) asRingDefinition.
	s add: rgmethod2.

	self assert: s size equals: 1.
	self assert: (s includes: rgmethod).
	self assert: (s includes: rgmethod2)
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testExistingMethodWithClass [
	| newMethod newClass |
	newClass := RGClassDefinition named: #OrderedCollection.
	newMethod := (RGMethodDefinition named: #add:)
		parent: newClass;
		protocol: 'adding';
		sourceCode:
			'add: newObject
									^self addLast: newObject'.

	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #add:.
	self assert: newMethod isMeta not.

	self assert: newMethod parent equals: newClass.
	self assert: newMethod parentName identicalTo: newClass name.

	self assert: newMethod parent parent identicalTo: Smalltalk globals.
	self assert: newMethod realClass equals: OrderedCollection.
	self assert: newMethod compiledMethod equals: (OrderedCollection compiledMethodAt: #add:)
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testExistingMethodWithPointer [

	| newMethod |
	newMethod := (OrderedCollection >> #size) asActiveRingDefinition.

	self assert: newMethod parent isNil.
	self assert: newMethod parentName identicalTo: #OrderedCollection.
	self assert: newMethod sourcePointer isNotNil.
	self assert: newMethod sourceCode isNotNil.
	self assert: newMethod protocol isNotNil.
	self assert: newMethod stamp isNotNil.
	self deny: newMethod isExtension
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testExistingMethodWithoutClass [
	"its parent class is not assigned only its name"

	| newMethod |
	newMethod := (RGMethodDefinition named: #add:)
		parentName: #OrderedCollection;
		selector: #add:;
		isMeta: false;
		protocol: 'adding';
		sourceCode:
			'add: newObject
									^self addLast: newObject'.

	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #add:.
	self assert: newMethod isMeta not.
	self assert: newMethod protocol equals: 'adding'.
	self assert: newMethod fullName equals: #'OrderedCollection>>add:'.
	self
		assert: newMethod sourceCode
		equals:
			'add: newObject
									^self addLast: newObject'.
	self assert: newMethod hasStamp not.
	self assert: newMethod parent isNil.
	self assert: newMethod parentName identicalTo: #OrderedCollection.

	self assert: newMethod environment identicalTo: Smalltalk globals.
	self assert: newMethod realClass equals: OrderedCollection.
	self assert: newMethod compiledMethod equals: (OrderedCollection compiledMethodAt: #add:)
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testExtensionMethod [
	| newMethod newClass newPackage newPackageExt |

	newMethod:= (RGMethodDefinition named: #+)
					isExtension: true.
	self assert: (newMethod protocol isNil).
	self assert: (newMethod isExtension).

	newMethod:= (Collection >> #+) asRingDefinition.
	self assert: (newMethod isMethod).
	self assert: newMethod protocol equals: #'*Collections-arithmetic'.
	self assert: (newMethod isExtension).

	newPackage := RGPackageDefinition named: #Package.
	newPackageExt := RGPackageDefinition named:  #PackageExtensions.
	newClass := RGClassDefinition named: #Class.
	newMethod := (RGMethodDefinition named: #foo) parent: newClass.
	newPackage addClass: newClass.
	newMethod package: newPackageExt.
	self assert: (newMethod isExtension)
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testIsAbstractExistingMethod [
	"testing existing ring method isAbstract"

	| method |
	method := (RGMethodDefinition class >> #class:selector:) asRingDefinition.
	self assert: method isActive.
	self deny: method isAbstract
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testIsAbstractNonExistingMethod [
	"testing non existing ring method isAbstract"

	| newMethod newClass |
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #foo:) parent: newClass.
	self assert: newMethod isPassive.
	self deny: newMethod isAbstract
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testIsDeprecatedExistingMethod [

	| method |
	method := (SUnitTest >> #deprecatedMessage) asRingDefinition.
	self assert: method isDeprecated .

]

{ #category : 'testing' }
RGMethodDefinitionTest >> testIsTestMethod [

	| rgMethod |
	rgMethod := (RGMethodDefinitionTest >> #testSorting) asRingDefinition.
	self assert: rgMethod isTestMethod.

	rgMethod := (OrderedCollection >> #size) asRingDefinition.
	self deny: rgMethod isTestMethod.

	rgMethod := RGMethodDefinition named: #testUndefinedVariable.
	self assert: rgMethod methodClass isNil.
	self deny: rgMethod isTestMethod.

	rgMethod := RGMethodDefinition new
		            parent: RGMethodDefinitionTest asRingDefinition;
		            yourself.
	self assert: rgMethod selector isNil.
	self deny: rgMethod isTestMethod
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testMessagesExistingMethod [
	"accessing ring sent messages for active method"

	| method |
	method := (RGMethodDefinition class >> #class:selector:) asRingDefinition.
	self assert: method isActive.
	self assert: method messages equals: method compiledMethod messages
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testMessagesNonExistingMethodWithNoSource [
	"accessing ring sent messages for passive method with no source"

	| newMethod newClass |
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #class:selector:) parent: newClass.
	self assert: newMethod isPassive.
	self assert: newMethod messages equals: #()
]

{ #category : 'tests - accessing source' }
RGMethodDefinitionTest >> testMessagesNonExistingMethodWithSource [
	"accessing ring sent messages for passive method created with source"

	| newMethod newClass source |
	source := 'class: aClass selector: aSelector
              ^ self new; yourself'.
	newClass := RGClassDefinition named: #RGMethodDefinition.
	newMethod := (RGMethodDefinition named: #class:selector:) parent: newClass.
	newMethod sourceCode: source.
	self assert: newMethod isPassive.
	self assertCollection: newMethod messages hasSameElements: #( #new #yourself)
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testMethodEquality [
	| newMethod newClass |
	self assert: (OrderedCollection >> #size) asRingDefinition equals: (OrderedCollection >> #size) asRingDefinition.

	newMethod := (OrderedCollection >> #size) asRingDefinition
		sourceCode:
			'size
						^0'.
	self assert: (OrderedCollection >> #size) asRingDefinition equals: newMethod.

	newClass := RGClassDefinition named: #OrderedCollection.
	newMethod := (RGMethodDefinition named: #size) parent: newClass.
	self assert: (OrderedCollection >> #size) asRingDefinition equals: newMethod.

	newMethod := (RGMethodDefinition named: #size) parent: SortedCollection asRingDefinition.
	self deny: (OrderedCollection >> #size) asRingDefinition equals: newMethod
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testNonExistingMethodWithClass [
	"method does not exist in OrderedCollection"

	| newMethod newClass |
	newClass := RGClassDefinition named: #OrderedCollection.
	newClass withMetaclass.

	newMethod := (RGMethodDefinition named: #foo) parent: newClass classSide.
	newMethod
		sourceCode:
			'foo
									^true'.

	self assert: newMethod isMethod.
	self assert: newMethod selector identicalTo: #foo.
	self assert: newMethod isMeta.
	self assert: newMethod protocol equals: nil.

	self assert: newMethod parent equals: newClass classSide.
	self assert: newMethod parentName equals: newClass classSide name.

	self assert: newMethod environment identicalTo: Smalltalk globals.
	self assert: newMethod realClass equals: OrderedCollection class.
	self assert: newMethod compiledMethod isNil
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testReadFrom [
	| st rg |
	rg := (Point >> #x) asRingDefinition.
	st := String
		streamContents: [ :s |
			rg storeOn: s.
			s contents ].
	self assert: (Object readFrom: st) equals: rg
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testSameMethodInSet [
	| s rgmethod |
	s := Set new.
	rgmethod := (OrderedCollection >> #size) asRingDefinition.
	s add: rgmethod.
	self assert: (s includes: rgmethod).

	s add: rgmethod.
	self assert: s size equals: 1.
	self assert: (s includes: rgmethod)
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testSorting [

	| rgMethod1 rgMethod2 |
	rgMethod1 := RGMethodDefinition realClass: RGInstanceVariableDefinition selector: #isInstanceVariable.
	rgMethod2 := RGMethodDefinition realClass: RGElementDefinition selector: #isMeta.
	self assert: rgMethod2 <= rgMethod1.

	rgMethod1 := RGMethodDefinition realClass: RGElementDefinition selector: #parentName.
	self assert: rgMethod2 <= rgMethod1
]

{ #category : 'tests' }
RGMethodDefinitionTest >> testStoreOn [
	| st |
	st := String
		streamContents: [ :s |
			(Point >> #x) asRingDefinition storeOn: s.
			s contents ].
	self assert: st equals: '(RGMethodDefinition className: ''Point'' selector: #x isMeta: false)'
]
