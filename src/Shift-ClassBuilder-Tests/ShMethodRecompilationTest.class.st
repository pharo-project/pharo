"
I check which methods a class modification copies and which it compiles again (`ShMethodRecompilationPolicy`), and that the copies are the methods a compilation gives (`ShRecompilationOracle`).

The decisions are checked on a new version of a class built without installing it, so that the old class and its methods are still there to compare with.
"
Class {
	#name : 'ShMethodRecompilationTest',
	#superclass : 'ShClassModificationTest',
	#category : 'Shift-ClassBuilder-Tests-Recompilation',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Recompilation'
}

{ #category : 'asserting' }
ShMethodRecompilationTest >> assertMethodsAreTheOnesACompilationGives [

	self assertEmpty: (ShRecompilationOracle new differencesIn: self hierarchyClasses)
]

{ #category : 'building' }
ShMethodRecompilationTest >> build: aClass with: aBlock [
	"Build a new version of aClass changed by aBlock, without installing it"

	| builder |
	builder := ShiftClassBuilder new
		           fillFor: aClass;
		           yourself.
	aBlock value: builder.
	^ builder build
]

{ #category : 'building' }
ShMethodRecompilationTest >> buildHierarchyWithMethods [

	self buildHierarchy.
	self
		compileAll:
		#( 'a ^ a' 'a: anObject a := anObject' 'b ^ b' 'b: anObject b := anObject' 'answer ^ 42' 'sumWith: aNumber ^ #( 1 2 ) inject: a into: [ :sum :each | sum + each + aNumber + ([ :inner | inner + b ] value: 1) ]' )
		in: root.
	self compileAll: #( 'c ^ c' 'c: anObject c := anObject' 'aAndC ^ { a . c }' 'onlyA ^ a' ) in: subclassA.
	self compileAll: #( 'd ^ d' ) in: subclassB
]

{ #category : 'building' }
ShMethodRecompilationTest >> compileAll: aCollectionOfSources in: aBehavior [

	aCollectionOfSources do: [ :source | classFactory silentlyCompile: source in: aBehavior ]
]

{ #category : 'helpers' }
ShMethodRecompilationTest >> reasonsToRecompile: anOldBehavior in: aNewBehavior [
	"Answer, for each method of anOldBehavior, the reason to compile it again in aNewBehavior, or nil to copy it"

	| policy reasons |
	policy := ShMethodRecompilationPolicy from: anOldBehavior to: aNewBehavior.
	reasons := Dictionary new.
	anOldBehavior localSelectors do: [ :selector | reasons at: selector put: (policy reasonToRecompile: anOldBehavior >> selector) ].
	^ reasons
]

{ #category : 'helpers' }
ShMethodRecompilationTest >> reasonsToRecompile: aClass rebuiltWith: aBlock [

	^ self reasonsToRecompile: aClass in: (self build: aClass with: aBlock)
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testCopiedBlocksBelongToTheCopy [

	<ignoreNotImplementedSelectors: #( cleanBlocks )>
	| oldMethods |
	self buildHierarchyWithMethods.
	self compileAll: #( 'cleanBlocks ^ #( 1 2 ) collect: [ :each | [ :inner | inner ] value: each ]' ) in: root.
	oldMethods := #( sumWith: cleanBlocks ) collect: [ :selector | root >> selector ].

	self redefine: root slots: #( a b z ).

	"An old method can still run in a process: it keeps its own blocks"
	(#( sumWith: cleanBlocks ) collect: [ :selector | root >> selector ]) , oldMethods do: [ :method |
		method allBlocksDo: [ :block | self assert: block method identicalTo: method ] ].
	self assert: root new cleanBlocks equals: #( 1 2 )
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testCopiedMethodKeepsItsSourceAndProtocol [

	| before after |
	self buildHierarchyWithMethods.
	root classify: #answer under: 'answering'.
	before := root >> #answer.

	self redefine: root slots: #( a b z ).

	after := root >> #answer.
	self deny: after identicalTo: before.
	self assert: after sourceCode equals: before sourceCode.
	self assert: after sourcePointer equals: before sourcePointer.
	self assert: after protocolName equals: #answering.
	self assert: after methodClass identicalTo: root.
	self assert: after classBinding identicalTo: (root environment bindingOf: root name)
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testCopiedMethodsAreTheOnesACompilationGives [

	self buildHierarchyWithMethods.
	self redefine: root with: [ :builder | builder classSlots: #( counter ) ].
	self compileAll: #( 'newCollection ^ OrderedCollection new' 'withTemporary | z | z := 3. ^ z' 'superString ^ [ super printString ] value' ) in: subclassA.
	self compileAll: #( 'counter ^ counter' 'answer ^ 42' ) in: root class.
	"The options of a method change its blocks and its bytecodes"
	#( '- optionCleanBlockClosure' '- optionConstantBlockClosure' '- optionInlineIf' '+ optionLongIvarAccessBytecodes' ) withIndexDo: [ :option :index |
		self
			compileAll: { 'withOption' , index printString , ' <compilerOptions: #( ' , option , ' )> ^ { a. #( 1 2 ). [ 3 ]. #( 4 ) collect: [ :each | each even ifTrue: [ b ] ] }' }
			in: root ].

	{
		[ :builder | builder slots: #( a b z ) ].
		[ :builder | builder slots: #( z a b ) ].
		[ :builder | builder slots: #( b a ) ].
		[ :builder | builder slots: #( b ) ].
		[ :builder | builder sharedVariables: #( OrderedCollection ) ].
		[ :builder | builder sharedVariables: #(  ) ].
		[ :builder | builder classSlots: #( first counter ) ].
		[ :builder | builder classSlots: #(  ) ] } do: [ :change |
			self redefine: root with: change.
			self assertMethodsAreTheOnesACompilationGives ].

	self redefine: subclassA with: [ :builder | builder superclass: Object ].
	self assertMethodsAreTheOnesACompilationGives
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsFollowTheSlotsOfTheClassGivenInAnotherOrder [
	"The class definition gives the slots of the class itself, not copies: they take their new index in the old version of the class too"

	self buildHierarchyWithMethods.

	self redefine: root slots: {
			(root slotNamed: #b).
			(root slotNamed: #a) }.

	self assertMethodsAreTheOnesACompilationGives
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsOfAClassWithItsOwnCompilerAreCompiled [

	| reasons |
	self buildHierarchyWithMethods.
	self compileAll: #( 'compiler ^ super compiler' ) in: root class.

	reasons := self reasonsToRecompile: subclassA rebuiltWith: [ :builder | builder slots: #( c z ) ].
	self assert: (reasons at: #c) equals: #compiler.

	"The compiler of the class side is not the one of the class: it comes from other messages"
	root class removeSelector: #compiler.
	self compileAll: #( 'classSideCompilerClass ^ super classSideCompilerClass' 'answer ^ 42' ) in: root class.

	reasons := self reasonsToRecompile: root class in: (self build: root with: [ :builder | builder slots: #( a b z ) ]) class.
	self assert: (reasons at: #answer) equals: #compiler
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsOfASubclassUseTheNewDefaultOfAnInheritedVariable [
	"The class installer replaces the variables of the root before it rebuilds the subclasses: the old methods already hold the new variables. A default can be equal to the former one and of another class"

	self buildHierarchy.
	{
		(LazyClassVariable -> 1).
		(LazyClassVariable -> 1.0).
		(LazyClassVariable -> 20).
		(ClassVariable -> nil).
		(LazyClassVariable -> 7) } withIndexDo: [ :variable :index |
		self redefine: root with: [ :builder |
			builder
				slots: {
						(#slot => LazySlot default: variable value).
						('new' , index printString) asSymbol };
				sharedVariables: { (variable value
						 ifNil: [ #Variable ]
						 ifNotNil: [ :default | #Variable => LazyClassVariable default: default ]) } ].
		index = 1 ifTrue: [
			self compileAll: #( 'reset Variable := nil' ) in: root.
			self compileAll: #( 'values ^ { slot. Variable }' ) in: root.
			self compileAll: #( 'inheritedValues ^ { slot. [ Variable ] value }' ) in: subclassA.
			self compileAll: #( 'inheritedValues ^ { Variable }' ) in: subclassA class ].

		{
			(root new -> #values).
			(subclassA new -> #inheritedValues).
			(subclassA -> #inheritedValues) } do: [ :message |
			root new perform: #reset.
			(message key perform: message value) do: [ :value |
				self assert: value equals: variable value.
				self assert: value class equals: variable value class ] ] ]
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatAToolChangedAreCompiled [
	"A method with meta links, an FFI method that was called or a method proxy have other properties, literals or classes than the ones a compilation gives"

	| newRoot reasons |
	self buildHierarchyWithMethods.
	self compileAll: #( 'withArray ^ #( 1 2 )' 'namedPrimitive <primitive: ''primitiveNone'' module: ''NoPlugin''>' ) in: root.
	(root >> #namedPrimitive) literals first beReadOnlyLiteral.
	root >> #answer propertyAt: #reflectiveMethod put: root >> #answer.
	(root >> #withArray) literals first setIsReadOnlyObject: false.
	root >> #sumWith: literalAt: 1 put: Object new.
	newRoot := self build: root with: [ :builder | builder slots: #( a b z ) ].

	reasons := self reasonsToRecompile: root in: newRoot.
	self assert: (reasons at: #answer) equals: #modifiedMethod.
	self assert: (reasons at: #withArray) equals: #literal.
	self assert: (reasons at: #namedPrimitive) equals: #modifiedMethod.
	self assert: (reasons at: #sumWith:) equals: #literal.
	self assert: (reasons at: #a) isNil.

	"An object that is not a method can replace a method"
	self assert: ((ShMethodRecompilationPolicy from: root to: newRoot) reasonToRecompile: Object new) equals: #modifiedMethod
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatSendAnExtensionTheirPackageNowSeesAreCompiled [

	| reasons |
	self buildHierarchy.
	self
		compileAll: #( 'answer ^ 42' 'sender ^ self answer' 'senderInBlock ^ [ :each | each answer ]' 'binarySender ^ self + 1' 'inlinedSender ^ self ifNil: [ 1 ]' 'casesSender ^ 1 caseOf: { [ 1 ] -> [ 2 ] }' 'other ^ self sender' )
		in: root.
	#( answer + ifNil: -> ) do: [ :selector | root package defineScopedSelector: selector ].

	reasons := self reasonsToRecompile: root rebuiltWith: [ :builder | builder slots: #( a b z ) ].
	#( sender senderInBlock binarySender inlinedSender casesSender ) do: [ :selector | self assert: (reasons at: selector) equals: #extension ].
	#( answer other ) do: [ :selector | self assert: (reasons at: selector) isNil ].

	self redefine: root slots: #( a b z ).
	self assertMethodsAreTheOnesACompilationGives
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatUseAClassVariableAreCompiled [
	"Even when it does not change: the old definition of the variable of a superclass or of a pool can be lost"

	| pool reasons |
	pool := classFactory make: [ :builder |
		        builder
			        superclass: SharedPool;
			        sharedVariables: #( Pooled ) ].
	self buildHierarchy.
	self redefine: root with: [ :builder |
		builder
			sharedVariables: #( Counter );
			sharedPools: { pool } ].
	self compileAll: #( 'counter ^ [ Counter ] value' 'pooled ^ Pooled' 'answer ^ 42' ) in: subclassA.
	self compileAll: #( 'counter ^ Counter' ) in: subclassA class.

	reasons := self reasonsToRecompile: subclassA rebuiltWith: [ :builder | builder slots: #( c z ) ].
	self assert: (reasons at: #counter) equals: #literal.
	self assert: (reasons at: #pooled) equals: #literal.
	self assert: (reasons at: #answer) isNil.

	reasons := self reasonsToRecompile: subclassA class in: (self build: subclassA with: [ :builder | builder slots: #( c z ) ]) class.
	self assert: (reasons at: #counter) equals: #literal
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatUseAFieldThatMovedAfterManyLiteralsAreCompiled [
	"The bytecode that writes the field comes right after one that has an extension"

	| reasons |
	self buildHierarchyWithMethods.
	self
		compileAll: {
				('writingA ' , self sourceWithManyLiterals , ' ^ a := self printString').
				('writingB ' , self sourceWithManyLiterals , ' ^ b := self printString') }
		in: root.

	reasons := self reasonsToRecompile: root rebuiltWith: [ :builder | builder slots: #( a z b ) ].

	self assert: (reasons at: #writingA) isNil.
	self assert: (reasons at: #writingB) equals: #fieldMoved
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatUseAFieldThatMovedAreCompiled [

	| reasons |
	self buildHierarchyWithMethods.

	reasons := self reasonsToRecompile: root rebuiltWith: [ :builder | builder slots: #( a z b ) ].

	"sumWith: uses b in a nested block only"
	#( b b: sumWith: ) do: [ :selector | self assert: (reasons at: selector) equals: #fieldMoved ].
	#( a a: answer ) do: [ :selector | self assert: (reasons at: selector) isNil ]
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatUseAGlobalThatANewClassVariableHidesAreCompiled [

	| newRoot newSubclass reasons |
	self buildHierarchyWithMethods.
	self compileAll: #( 'newCollection ^ OrderedCollection new' ) in: subclassA.
	newRoot := self build: root with: [ :builder | builder sharedVariables: #( OrderedCollection ) ].
	newSubclass := self build: subclassA with: [ :builder | builder superclass: newRoot ].

	reasons := self reasonsToRecompile: subclassA in: newSubclass.

	self assert: (reasons at: #newCollection) equals: #literal.
	self assert: (reasons at: #onlyA) isNil
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsThatUseASpecialSlotAreCompiled [
	"Even when it does not change: the code of the accesses can depend on the other slots"

	| reasons |
	self
		buildHierarchyWithRootSlots: {
				#a.
				(#virtual => ComputedSlot with: #class).
				(#lazy => LazySlot default: 1) }
		subclassASlots: #( c ).
	self compileAll: #( 'readVirtual ^ virtual' 'writeVirtual virtual := 1' 'lazy ^ [ lazy ] value' 'virtuality ^ a' ) in: subclassA.

	reasons := self reasonsToRecompile: subclassA rebuiltWith: [ :builder | builder slots: #( c z ) ].

	self assert: (reasons at: #readVirtual) equals: #specialSlot.
	self assert: (reasons at: #writeVirtual) isNotNil.
	self assert: (reasons at: #lazy) equals: #fieldMoved.
	self assert: (reasons at: #virtuality) isNil
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testMethodsWithATemporaryNamedLikeANewSlotAreCompiled [

	| reasons |
	self buildHierarchyWithMethods.
	self compileAll: #( 'withTemporary | z | z := 3. ^ z' ) in: root.

	reasons := self reasonsToRecompile: root rebuiltWith: [ :builder | builder slots: #( a b z ) ].

	self assert: (reasons at: #withTemporary) equals: #shadowedName.
	self assert: (reasons at: #answer) isNil
]

{ #category : 'tests' }
ShMethodRecompilationTest >> testSuperInABlockOfACopiedClassUsesTheNewSuperclass [
	"The block holds the class where the search of the method begins"

	| copy other |
	self buildHierarchy.
	other := classFactory newClass.
	{
		(root -> 1).
		(other -> 2) } do: [ :association |
		{
			association key.
			association key class } do: [ :behavior | self compileAll: { 'answer ^ ' , association value printString } in: behavior ] ].
	{
		subclassA.
		subclassA class } do: [ :behavior | self compileAll: #( 'answer ^ [ super answer ] value' ) in: behavior ].

	copy := subclassA duplicateClassWithNewName: classFactory newBehaviorName.
	classFactory registerBehavior: copy.
	copy := self redefine: copy with: [ :builder | builder superclass: other ].

	self assert: copy new answer equals: 2.
	self assert: copy answer equals: 2
]
