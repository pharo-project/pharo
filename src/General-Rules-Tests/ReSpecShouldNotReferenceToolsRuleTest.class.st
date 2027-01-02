Class {
	#name : 'ReSpecShouldNotReferenceToolsRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#instVars : [
		'classFactory'
	],
	#category : 'General-Rules-Tests-Optimization',
	#package : 'General-Rules-Tests',
	#tag : 'Optimization'
}

{ #category : 'running' }
ReSpecShouldNotReferenceToolsRuleTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: SystemEnvironment new
]

{ #category : 'running' }
ReSpecShouldNotReferenceToolsRuleTest >> tearDown [

	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
ReSpecShouldNotReferenceToolsRuleTest >> testRule [

	| presenterClass class |
	"StPresenter is defined in NewTools, which is loaded after this test"
	presenterClass := self class environment at: #StPresenter ifAbsent: [ ^ self skip: 'NewTools is not loaded' ].
	"Install the global so the following code compiles"
	classFactory environment at: #Smalltalk put: nil.
	class := classFactory make: [ :builder |
		         builder superclass: presenterClass ].

	class
		compile: 'method ^ Smalltalk tools inspector'
		classified: 'initialization'.

	self
		assert: (self myCritiquesOnMethod: class >> #method) size
		equals: 1
]

{ #category : 'tests' }
ReSpecShouldNotReferenceToolsRuleTest >> testRuleNotViolated [

	self generateMethod: 'method ^ Smalltalk tools workspace open '.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]
