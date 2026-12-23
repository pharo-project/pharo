"
I decide whether a method of a class that is rebuilt can be copied into the new class, or must be compiled again from its source. I work on one side, the instance side or the class side: `ShMethodRecompiler` creates one of me per side.

I am given the old behavior and the new behavior, built but not installed. `#reasonToRecompile:` answers nil when a compilation in the new behavior would give the same method, and a Symbol that names the reason to compile it otherwise:

- `#compiler`: the class redefines its compiler, which can make anything of a source.
- `#modifiedMethod`: the method is not as a compilation leaves it, as far as its class and its properties show. A tool replaced or changed it: a method with meta links, or an FFI method that was called, for example. The virtual machine changes the named primitives: it writes in their first literal where it found the primitive, or that it did not find it.
- `#fieldMoved`: the method or one of its blocks accesses a field that does not hold the same instance variable in the new behavior, or the field of a slot that is not a plain instance variable.
- `#literal`: the method holds a literal that depends on more than its source: a class variable, a pool variable, a global that its name does not mean in the new behavior, or the binding of the class for a send to super in a block.
- `#extension`: the class is an `Extension`, whose method installer gives a scoped selector to a method that has just been compiled. Or the method sends the selector of an extension that its package sees, but was compiled when the package did not see it, for example because the class was in another package.
- `#specialSlot`: the source names a slot that is not a plain instance variable, such as a `LazySlot` or a `BooleanSlot`. The slot chooses the code of its accesses, and this code can depend on its definition and on the other slots.
- `#shadowedName`: the source names a slot or a variable that the new behavior adds: a temporary, an argument or an undeclared variable of this name would now mean another variable.

## Design Rationale

- I am conservative: I name what can be copied, all the rest is compiled. A wrong copy is silent, a needless compilation only costs time. The tests compare every method with a compilation from its source after random modifications of copies of real hierarchies.
- I know that a method is not the one its source gives only as far as its class, properties and literals show. A method whose bytecodes a program changed, or whose literal it replaced by another plain one, and a method compiled for another class and added with `#addSelector:withMethod:`, are copied as they are.
- I do not compare the definitions of the class variables and of the special slots: every method that uses them is compiled. The code of an access depends on the definition, for example on the default of a `LazyClassVariable`, and the old definition can be lost: the class installer replaces the class variables of a class before it rebuilds its subclasses, and does not rebuild the users of a shared pool. Few methods use them, about 3 % for the class variables.
- I look at the source only for the names of the special slots and for the added names, by searching the names as whole identifiers. Most methods need no source.

## Variables

### Instance variables

- **oldBehavior** (`Behavior`): the class or metaclass whose methods are copied or compiled.
- **newBehavior** (`Behavior`): the class or metaclass that replaces it, built but not installed.
- **movedFieldIndexes** (`Collection` of `Integer`): the fields of the old behavior that do not hold the same instance variable in the new behavior.
- **namesOfSpecialSlots** (`Collection` of `Symbol`): the names of the slots of the old and the new behavior that are not plain instance variables.
- **addedNames** (`Collection` of `Symbol`): the names of the slots and class variables that the new behavior sees and the old one did not.
- **usesItsOwnCompiler** (`Boolean`): whether the old class redefines the compiler of its methods.
"
Class {
	#name : 'ShMethodRecompilationPolicy',
	#superclass : 'Object',
	#instVars : [
		'oldBehavior',
		'newBehavior',
		'movedFieldIndexes',
		'namesOfSpecialSlots',
		'addedNames',
		'usesItsOwnCompiler'
	],
	#category : 'Shift-ClassBuilder-Builder',
	#package : 'Shift-ClassBuilder',
	#tag : 'Builder'
}

{ #category : 'instance creation' }
ShMethodRecompilationPolicy class >> from: anOldBehavior to: aNewBehavior [

	^ self new
		  oldBehavior: anOldBehavior;
		  newBehavior: aNewBehavior;
		  compareBehaviors;
		  yourself
]

{ #category : 'testing' }
ShMethodRecompilationPolicy class >> isPlain: aSlot [
	"Answer whether aSlot is an instance variable, whose accesses only depend on its field"

	^ aSlot class == InstanceVariableSlot
]

{ #category : 'comparing' }
ShMethodRecompilationPolicy class >> movedFieldIndexesFrom: anOldBehavior to: aNewBehavior [
	"Answer the fields of the instances of anOldBehavior that do not hold the same instance variable in aNewBehavior. A code of anOldBehavior that accesses one of them is wrong on an instance of aNewBehavior"

	| oldNames newNames |
	oldNames := self namesOfFieldsOf: anOldBehavior.
	newNames := self namesOfFieldsOf: aNewBehavior.
	^ (1 to: oldNames size) select: [ :index | (oldNames at: index) isNil or: [ (oldNames at: index) ~= (newNames at: index ifAbsent: [ nil ]) ] ]
]

{ #category : 'comparing' }
ShMethodRecompilationPolicy class >> namesOfFieldsOf: aBehavior [
	"Answer the name of the instance variable that each field holds, or nil for a field of a special slot, which can hold anything. I count the fields instead of asking the slots for their index: a class definition that gives again a slot of the class puts the same slot in the old and in the new behavior, with its new index"

	| names |
	names := OrderedCollection new.
	aBehavior classLayout allSlots do: [ :slot | (self isPlain: slot) ifTrue: [ names add: slot name ] ifFalse: [ slot size timesRepeat: [ names add: nil ] ] ].
	^ names
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> accessesMovedField: aCompiledMethod [
	"CompiledCode>>#accessesField: looks into the blocks too"

	^ movedFieldIndexes anySatisfy: [ :index | aCompiledMethod accessesField: index ]
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> canCopyLiteral: aLiteral [
	"Literals that the source alone gives, and globals. A compilation makes the arrays and strings read-only: one that is not was changed, or can be"

	aLiteral isCompiledBlock ifTrue: [ ^ true ].
	aLiteral isBlock ifTrue: [ ^ aLiteral isClean ].
	aLiteral isVariableBinding ifTrue: [ ^ self isSameGlobal: aLiteral ].
	^ aLiteral isLiteral and: [ aLiteral isSymbol or: [ aLiteral isReadOnlyObject ] ]
]

{ #category : 'initialization' }
ShMethodRecompilationPolicy >> compareBehaviors [
	"Compute once what the decisions need"

	movedFieldIndexes := self class movedFieldIndexesFrom: oldBehavior to: newBehavior.
	namesOfSpecialSlots := (oldBehavior allSlots , newBehavior allSlots reject: [ :slot | self class isPlain: slot ]) collect: [ :slot | slot name ] as: Set.
	addedNames := (self namesSeenBy: newBehavior) copyWithoutAll: (self namesSeenBy: oldBehavior).
	usesItsOwnCompiler := self redefinesItsCompiler: oldBehavior
]

{ #category : 'testing' }
ShMethodRecompilationPolicy >> isAsCompiled: aCompiledMethod [
	"Answer whether aCompiledMethod has the class and the properties that a compilation and the installation of its result give. The tools that replace or change a method, such as the meta links, the FFI or a test coverage, use another class, other properties or literals. An object that is not a method can stand for one too"

	aCompiledMethod class == CompiledMethod ifFalse: [ ^ false ].
	"The virtual machine writes the result of its lookup in the first literal"
	aCompiledMethod isNamedPrimitive ifTrue: [ ^ false ].
	aCompiledMethod propertyKeysAndValuesDo: [ :key :value | (#( argumentNames containsHalt extensionPackage source ) includes: key) ifFalse: [ ^ false ] ].
	^ true
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> isIdentifierCharacterAt: anIndex in: aString [

	^ (anIndex between: 1 and: aString size) and: [ (aString at: anIndex) isAlphaNumeric or: [ (aString at: anIndex) = $_ ] ]
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> isSameGlobal: aLiteralVariable [
	"Answer whether aLiteralVariable is the global that its name means in the new behavior. The class variables, the variables of the pools, the undeclared variables and the deprecated ones are of other classes. A block that sends to super holds a copy of the variable of its class, which no name gives"

	^ aLiteralVariable class == GlobalVariable and: [ (newBehavior lookupVar: aLiteralVariable key) == aLiteralVariable ]
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> namesSeenBy: aBehavior [
	"The names of the slots, class variables and pool variables that the methods of aBehavior see"

	| names |
	names := aBehavior allSlots collect: [ :slot | slot name ] as: Set.
	names addAll: aBehavior instanceSide allClassVarNames.
	aBehavior instanceSide allSharedPools do: [ :pool | names addAll: pool classVarNames ].
	^ names
]

{ #category : 'accessing' }
ShMethodRecompilationPolicy >> newBehavior: aBehavior [

	newBehavior := aBehavior
]

{ #category : 'accessing' }
ShMethodRecompilationPolicy >> oldBehavior: aBehavior [

	oldBehavior := aBehavior
]

{ #category : 'deciding' }
ShMethodRecompilationPolicy >> reasonToRecompile: aCompiledMethod [
	"Answer nil when aCompiledMethod of the old behavior can be copied into the new behavior, else a Symbol that names why it must be compiled again from its source"

	usesItsOwnCompiler ifTrue: [ ^ #compiler ].
	newBehavior isExtension ifTrue: [ ^ #extension ].
	(self isAsCompiled: aCompiledMethod) ifFalse: [ ^ #modifiedMethod ].
	(self accessesMovedField: aCompiledMethod) ifTrue: [ ^ #fieldMoved ].
	aCompiledMethod withAllNestedLiteralsDo: [ :literal | (self canCopyLiteral: literal) ifFalse: [ ^ #literal ] ].
	(self sendsUnscopedExtension: aCompiledMethod) ifTrue: [ ^ #extension ].
	^ self sourceReasonFor: aCompiledMethod
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> redefinesItsCompiler: aBehavior [
	"The compiler of a class, on both sides, comes from messages to the class that Class and its superclasses implement"

	| metaclass |
	metaclass := aBehavior instanceSide class.
	^ #( compiler compilerClass classSideCompiler classSideCompilerClass ) anySatisfy: [ :selector |
		  (Class includesBehavior: (metaclass lookupSelector: selector) methodClass) not ]
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> sendsUnscopedExtension: aCompiledMethod [
	"Answer whether aCompiledMethod sends, as a plain symbol, a selector for which its package sees an extension: a compilation would send the scoped selector. The sends that are already scoped are not copied either, see #canCopyLiteral:.
	A method keeps the selectors of the messages that the compiler inlines, except the -> of the cases of a caseOf:"

	^ (newBehavior packageToRecompile: aCompiledMethod) scopedSelectors keys anySatisfy: [ :selector |
		  (aCompiledMethod hasSelector: selector) or: [ selector = #-> and: [ #( caseOf: caseOf:otherwise: ) anySatisfy: [ :each | aCompiledMethod hasSelector: each ] ] ] ]
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> source: aString names: aSymbol [
	"Answer whether aSymbol is a whole identifier in aString: an occurrence that no letter, digit or underscore extends"

	| start |
	start := 0.
	[ (start := aString indexOfSubCollection: aSymbol startingAt: start + 1) > 0 ] whileTrue: [
		((self isIdentifierCharacterAt: start - 1 in: aString) or: [ self isIdentifierCharacterAt: start + aSymbol size in: aString ]) ifFalse: [ ^ true ] ].
	^ false
]

{ #category : 'private' }
ShMethodRecompilationPolicy >> sourceReasonFor: aCompiledMethod [
	"The reasons found in the source of the method. Most of the time there is no name to look for, and the source is not read"

	| source |
	(namesOfSpecialSlots isEmpty and: [ addedNames isEmpty ]) ifTrue: [ ^ nil ].
	source := aCompiledMethod sourceCode.
	(namesOfSpecialSlots anySatisfy: [ :name | self source: source names: name ]) ifTrue: [ ^ #specialSlot ].
	(addedNames anySatisfy: [ :name | self source: source names: name ]) ifTrue: [ ^ #shadowedName ].
	^ nil
]
