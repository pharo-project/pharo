"
I check that the methods of classes are the ones a compilation of their source gives: the copies that `ShMethodRecompiler` makes instead of compiling must not differ from a compilation.

I compile again the source of every method of a class and of its metaclass, without installing it, and compare it with the installed method: header, bytecodes, literals, compiled blocks included, selector and class binding. I also check that the installed method knows its class and that its blocks know their method. `#differencesIn:` answers a description of each difference, empty when there is none.

## Design Rationale

- The properties are not compared: a method that has a source pointer has no `#source` property, while a method compiled from a string has one.
- A literal variable is compared by kind, name and value, and a binding without name by value: a block that sends to super keeps a copy of the class binding.
"
Class {
	#name : 'ShRecompilationOracle',
	#superclass : 'Object',
	#category : 'Shift-ClassBuilder-Tests-Recompilation',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Recompilation'
}

{ #category : 'checking' }
ShRecompilationOracle >> differencesIn: aCollectionOfClasses [
	"Answer a description of each method of the classes and of their metaclasses that differs from a compilation of its source"

	^ aCollectionOfClasses flatCollect: [ :class | (self differencesInBehavior: class) , (self differencesInBehavior: class classSide) ]
]

{ #category : 'private' }
ShRecompilationOracle >> differencesInBehavior: aBehavior [

	^ aBehavior localSelectors flatCollect: [ :selector | self differencesOf: (aBehavior compiledMethodAt: selector) in: aBehavior ]
]

{ #category : 'private' }
ShRecompilationOracle >> differencesOf: aCompiledMethod in: aBehavior [

	| name differences compiled |
	name := aCompiledMethod printString.
	differences := OrderedCollection new.
	aCompiledMethod methodClass == aBehavior ifFalse: [ differences add: name , ' answers another class: ' , aCompiledMethod methodClass printString ].
	aCompiledMethod allBlocksDo: [ :block | block method == aCompiledMethod ifFalse: [ differences add: name , ' has a block of another method' ] ].
	compiled := aBehavior compiler
		            source: aCompiledMethod sourceCode;
		            class: aBehavior;
		            package: (aBehavior packageToRecompile: aCompiledMethod);
		            permitFaulty: true;
		            compileOrFail.
	(self is: aCompiledMethod sameAs: compiled) ifFalse: [ differences add: name , ' differs from a compilation of its source' ].
	^ differences
]

{ #category : 'private' }
ShRecompilationOracle >> is: aCompiledMethod sameAs: anotherCompiledMethod [

	(self isCode: aCompiledMethod sameAs: anotherCompiledMethod) ifFalse: [ ^ false ].
	^ aCompiledMethod selector = anotherCompiledMethod selector and: [
		  aCompiledMethod classBinding key = anotherCompiledMethod classBinding key and: [ aCompiledMethod classBinding value == anotherCompiledMethod classBinding value ] ]
]

{ #category : 'private' }
ShRecompilationOracle >> isCode: aCompiledCode sameAs: anotherCompiledCode [
	"Same header, bytecodes and literals, without the last ones: the selector or the outer code, and the class binding"

	aCompiledCode header = anotherCompiledCode header ifFalse: [ ^ false ].
	aCompiledCode bytecodes = anotherCompiledCode bytecodes ifFalse: [ ^ false ].
	^ (1 to: aCompiledCode numLiterals - aCompiledCode literalsToSkip) allSatisfy: [ :index | self isLiteral: (aCompiledCode literalAt: index) sameAs: (anotherCompiledCode literalAt: index) ]
]

{ #category : 'private' }
ShRecompilationOracle >> isLiteral: aLiteral sameAs: anotherLiteral [

	aLiteral == anotherLiteral ifTrue: [ ^ true ].
	aLiteral isCompiledBlock ifTrue: [ ^ anotherLiteral isCompiledBlock and: [ self isCode: aLiteral sameAs: anotherLiteral ] ].
	(aLiteral isBlock and: [ aLiteral isClean ]) ifTrue: [ ^ anotherLiteral isBlock and: [ anotherLiteral isClean and: [ self isCode: aLiteral compiledBlock sameAs: anotherLiteral compiledBlock ] ] ].
	aLiteral isVariableBinding ifTrue: [ ^ anotherLiteral isVariableBinding and: [ self isVariable: aLiteral sameAs: anotherLiteral ] ].
	^ aLiteral literalEqual: anotherLiteral
]

{ #category : 'private' }
ShRecompilationOracle >> isVariable: aLiteralVariable sameAs: anotherLiteralVariable [
	"A binding without name is the class binding that a block keeps for its super sends"

	(aLiteralVariable key isNil or: [ anotherLiteralVariable key isNil ]) ifTrue: [ ^ aLiteralVariable value == anotherLiteralVariable value ].
	^ aLiteralVariable class == anotherLiteralVariable class and: [ aLiteralVariable key = anotherLiteralVariable key and: [ aLiteralVariable value == anotherLiteralVariable value ] ]
]
