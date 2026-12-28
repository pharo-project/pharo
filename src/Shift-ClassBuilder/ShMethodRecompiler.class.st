"
I give a class that is rebuilt the methods of the class it replaces, instance side and class side. A method that the modification does not change is copied; the others are compiled again from their source, as all were before. A `ShMethodRecompilationPolicy` decides for each method.

A class modification uses me for each class it rebuilds (`ShClassModification>>#build:`), and the class builder in `ShiftClassBuilder>>#compileMethods`, before the new class is installed.

## Implementation Notes

- A copy has its own properties and its own compiled blocks, whose outer code is the copy. It is installed with the method installer of the new class, without writing its source again, so that it keeps the source pointer and the protocol of the method it copies, as a compilation from the old class does.
- The announcements are suspended while the methods are installed: the new class is not installed yet.
- Only the methods defined in the classes (`Behavior>>#localSelectors`) are copied or compiled. The methods that a class has from its traits are installed afterwards through its trait composition, by the builder enhancer of Traits: compiled in the class, a method of a trait would become a method of the class, and the changes of the trait would no longer reach it.

## Variables

### Instance variables

- **oldClass** (`Class`): the class whose methods I give.
- **newClass** (`Class`): the class that receives them, built but not installed.
"
Class {
	#name : 'ShMethodRecompiler',
	#superclass : 'Object',
	#instVars : [
		'oldClass',
		'newClass'
	],
	#category : 'Shift-ClassBuilder-Builder',
	#package : 'Shift-ClassBuilder',
	#tag : 'Builder'
}

{ #category : 'instance creation' }
ShMethodRecompiler class >> from: anOldClass to: aNewClass [

	^ self new
		  oldClass: anOldClass;
		  newClass: aNewClass;
		  yourself
]

{ #category : 'private' }
ShMethodRecompiler >> copy: aCompiledMethod into: aBehavior [
	"Install in aBehavior a copy of aCompiledMethod, as a compilation from its source does: the source is not written again, the protocol and the persistent properties are kept"

	| copy |
	copy := aCompiledMethod copy.
	copy methodClass: aBehavior.
	self copyBlocksOf: copy.
	aBehavior methodInstaller
		priorMethod: aCompiledMethod;
		logged: false;
		install: copy into: aBehavior compiler: nil
]

{ #category : 'private' }
ShMethodRecompiler >> copyBlock: aCompiledBlock outerCode: aCompiledCode [

	| copy |
	copy := aCompiledBlock copy.
	copy outerCode: aCompiledCode.
	self copyBlocksOf: copy.
	^ copy
]

{ #category : 'private' }
ShMethodRecompiler >> copyBlocksOf: aCompiledCode [
	"A copy shares the literals of the original: its compiled blocks and its clean blocks have the original as outer code. Replace them by copies whose outer code is aCompiledCode"

	1 to: aCompiledCode numLiterals - aCompiledCode literalsToSkip do: [ :index |
		| literal |
		literal := aCompiledCode literalAt: index.
		literal isCompiledBlock ifTrue: [ aCompiledCode literalAt: index put: (self copyBlock: literal outerCode: aCompiledCode) ].
		(literal isBlock and: [ literal isClean ]) ifTrue: [
			aCompiledCode literalAt: index put: (literal copy
				 compiledBlock: (self copyBlock: literal compiledBlock outerCode: aCompiledCode);
				 yourself) ] ]
]

{ #category : 'accessing' }
ShMethodRecompiler >> newClass: aClass [

	newClass := aClass
]

{ #category : 'accessing' }
ShMethodRecompiler >> oldClass: aClass [

	oldClass := aClass
]

{ #category : 'recompiling' }
ShMethodRecompiler >> recompile [
	"Give the new class and its metaclass the methods of the old ones, silently: the new class is not installed yet"

	newClass codeChangeAnnouncer suspendAllWhile: [
		self recompileMethodsOf: oldClass into: newClass.
		self recompileMethodsOf: oldClass classSide into: newClass classSide ]
]

{ #category : 'private' }
ShMethodRecompiler >> recompileMethodsOf: anOldBehavior into: aNewBehavior [

	| policy |
	anOldBehavior localSelectors ifEmpty: [ ^ self ].
	policy := ShMethodRecompilationPolicy from: anOldBehavior to: aNewBehavior.
	anOldBehavior localSelectors do: [ :selector |
		| method |
		method := anOldBehavior compiledMethodAt: selector.
		(policy reasonToRecompile: method) ifNil: [ self copy: method into: aNewBehavior ] ifNotNil: [ aNewBehavior compile: selector from: anOldBehavior ] ]
]
