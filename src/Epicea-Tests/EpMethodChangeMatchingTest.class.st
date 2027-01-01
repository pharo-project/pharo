"
I test `EpMethodChange>>#matches:` and `EpMethodModification>>#matches:` so Epicea log search matches both method selectors and method bodies (including previous source code in method modifications).
"
Class {
	#name : 'EpMethodChangeMatchingTest',
	#superclass : 'TestCase',
	#category : 'Epicea-Tests-Model',
	#package : 'Epicea-Tests',
	#tag : 'Model'
}

{ #category : 'helpers' }
EpMethodChangeMatchingTest >> methodDefinitionNamed: aSelector sourceCode: aString [

	^ (RGMethodDefinition named: aSelector)
		  parentName: #DummyClass;
		  sourceCode: aString;
		  yourself
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodAdditionDoesNotMatchUnrelatedString [

	| change |
	change := EpMethodAddition method: (self
			           methodDefinitionNamed: #computeTotal
			           sourceCode: 'computeTotal ^ self helperValue + 1').

	self deny: (change matches: 'nonexistentSymbol')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodAdditionMatchesBodyCaseInsensitive [

	| change |
	change := EpMethodAddition method: (self
			           methodDefinitionNamed: #computeTotal
			           sourceCode: 'computeTotal ^ self helperValue + 1').

	self assert: (change matches: 'helperValue').
	self assert: (change matches: 'HELPERVALUE')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodAdditionMatchesSelector [

	| change |
	change := EpMethodAddition method: (self
			           methodDefinitionNamed: #computeTotal
			           sourceCode: 'computeTotal ^ 42').

	self assert: (change matches: 'compute')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodAdditionWithNilSourceCodeMatchesSelectorOnly [

	| change |
	change := EpMethodAddition method: (self
			           methodDefinitionNamed: #computeTotal
			           sourceCode: nil).

	self assert: (change matches: 'computeTotal').
	self deny: (change matches: 'helperValue')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodModificationMatchesNewSourceBody [

	| change |
	change := EpMethodModification
		          oldMethod: (self
				           methodDefinitionNamed: #computeTotal
				           sourceCode: 'computeTotal ^ self legacyHelper')
		          newMethod: (self
				           methodDefinitionNamed: #computeTotal
				           sourceCode: 'computeTotal ^ self modernHelper').

	self assert: (change matches: 'modernHelper')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodModificationMatchesOldSourceBody [

	| change |
	change := EpMethodModification
		          oldMethod: (self
				           methodDefinitionNamed: #computeTotal
				           sourceCode: 'computeTotal ^ self legacyHelper')
		          newMethod: (self
				           methodDefinitionNamed: #computeTotal
				           sourceCode: 'computeTotal ^ self modernHelper').

	self assert: (change matches: 'legacyHelper')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testMethodRemovalMatchesBody [

	| change |
	change := EpMethodRemoval method: (self
			           methodDefinitionNamed: #obsoleteAction
			           sourceCode: 'obsoleteAction ^ self removedDependency').

	self assert: (change matches: 'removedDependency')
]

{ #category : 'tests' }
EpMethodChangeMatchingTest >> testOmEntryMatchesMethodBody [

	| change entry |
	change := EpMethodAddition method: (self
			           methodDefinitionNamed: #computeTotal
			           sourceCode: 'computeTotal ^ self searchedSender').
	entry := OmEntry content: change.

	self assert: (entry matches: 'searchedSender').
	self deny: (entry matches: 'unrelatedSender')
]
