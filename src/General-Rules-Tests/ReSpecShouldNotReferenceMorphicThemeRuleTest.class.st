Class {
	#name : 'ReSpecShouldNotReferenceMorphicThemeRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#instVars : [
		'classFactory'
	],
	#category : 'General-Rules-Tests-Optimization',
	#package : 'General-Rules-Tests',
	#tag : 'Optimization'
}

{ #category : 'running' }
ReSpecShouldNotReferenceMorphicThemeRuleTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: SystemEnvironment new
]

{ #category : 'running' }
ReSpecShouldNotReferenceMorphicThemeRuleTest >> tearDown [

	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
ReSpecShouldNotReferenceMorphicThemeRuleTest >> testRule [

	| presenterClass class |
	"StPresenter is defined in NewTools, which is loaded after this test"
	presenterClass := self class environment at: #StPresenter ifAbsent: [ ^ self skip: 'NewTools is not loaded' ].
	"Install the global so the following code compiles"
	classFactory environment at: #Smalltalk put: nil.
	class := classFactory make: [ :builder | builder superclass: presenterClass ].

	class compile: 'method ^ Smalltalk ui theme textColor' classified: 'initialization'.

	self assert: (self myCritiquesOnMethod: class >> #method) size equals: 1
]

{ #category : 'tests' }
ReSpecShouldNotReferenceMorphicThemeRuleTest >> testRuleNotViolated [

	self generateMethod: 'method ^ StandardFonts codeFont'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReSpecShouldNotReferenceMorphicThemeRuleTest >> testRuleReportsSpPresenterSubclasses [

	| class |
	classFactory environment at: #Smalltalk put: nil.
	class := classFactory make: [ :builder | builder superclass: SpPresenter ].

	class compile: 'method ^ Smalltalk ui theme textColor' classified: 'initialization'.

	self assert: (self myCritiquesOnMethod: class >> #method) size equals: 1
]

{ #category : 'tests' }
ReSpecShouldNotReferenceMorphicThemeRuleTest >> testRuleSelfThemeIsReported [

	| presenterClass class |
	"StPresenter is defined in NewTools, which is loaded after this test"
	presenterClass := self class environment at: #StPresenter ifAbsent: [ ^ self skip: 'NewTools is not loaded' ].
	classFactory environment at: #Smalltalk put: nil.
	class := classFactory make: [ :builder | builder superclass: presenterClass ].

	class compile: 'method ^ self theme textColor' classified: 'initialization'.

	self assert: (self myCritiquesOnMethod: class >> #method) size equals: 1
]
