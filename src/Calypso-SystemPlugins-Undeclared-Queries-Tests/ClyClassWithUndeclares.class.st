"
I am example class with methods which use undeclared variables.

These methods do not compile in strict mode, so my package can not contain them. The tests install them in their `setUp`, and remove them in their `tearDown`.
"
Class {
	#name : 'ClyClassWithUndeclares',
	#superclass : 'Object',
	#category : 'Calypso-SystemPlugins-Undeclared-Queries-Tests',
	#package : 'Calypso-SystemPlugins-Undeclared-Queries-Tests'
}

{ #category : 'installing' }
ClyClassWithUndeclares class >> installMethodsWithUndeclares [

	self codeChangeAnnouncer suspendAllWhile: [
		self sourcesWithUndeclares do: [ :source |
			OpalCompiler new
				class: self;
				protocol: 'with undeclares';
				logged: false;
				permitUndeclared: true;
				install: source ] ]
]

{ #category : 'installing' }
ClyClassWithUndeclares class >> removeMethodsWithUndeclares [

	self selectors do: [ :selector | self removeSelectorSilently: selector ]
]

{ #category : 'installing' }
ClyClassWithUndeclares class >> sourcesWithUndeclares [

	^ #( 'method1WithUndeclares
	^undeclaredStubInstVar1 printString' 'method2WithUndeclares
	undeclaredStubInstVar2 := 100' )
]

{ #category : 'without undeclares' }
ClyClassWithUndeclares class >> withFloatReturn [
	^10.2
]
