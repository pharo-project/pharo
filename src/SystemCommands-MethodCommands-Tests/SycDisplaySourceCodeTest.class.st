"
I test the short source code that the source code commands show in their names, as in 'Break on ""between:and:""'.
"
Class {
	#name : 'SycDisplaySourceCodeTest',
	#superclass : 'TestCase',
	#category : 'SystemCommands-MethodCommands-Tests-Tests',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
SycDisplaySourceCodeTest >> testMessageAndMethodNodesDisplayTheirSelectorAsAString [

	| method message |
	method := OCParser parseMethod: 'foo: x ^ x between: 1 and: 2'.
	message := method statements first value.
	self assert: method displaySourceCode equals: 'foo:'.
	self assert: message displaySourceCode equals: 'between:and:'.
	self deny: method displaySourceCode isSymbol.
	self deny: message displaySourceCode isSymbol
]
