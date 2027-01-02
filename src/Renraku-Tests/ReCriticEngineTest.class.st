"
I test that the critiques of a class and of a method are the ones of the rules that apply to them.
"
Class {
	#name : 'ReCriticEngineTest',
	#superclass : 'TestCase',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'accessing' }
ReCriticEngineTest >> rules [

	^ { ReNoCommentRuleForTest. ReWrongProtocolRuleForTest. ReRewriteRuleForTest }
]

{ #category : 'running' }
ReCriticEngineTest >> setUp [

	super setUp.
	self rules do: [ :each | each enabled: true ]
]

{ #category : 'running' }
ReCriticEngineTest >> tearDown [

	self rules do: [ :each | each enabled: false ].
	super tearDown
]

{ #category : 'tests' }
ReCriticEngineTest >> testClassRule [

	self assert: (ReFixtureForTest critiques anySatisfy: [ :each | each rule class = ReNoCommentRuleForTest ]).
	self assert: (ReCommentedFixtureForTest critiques noneSatisfy: [ :each | each rule class = ReNoCommentRuleForTest ])
]

{ #category : 'tests' }
ReCriticEngineTest >> testMethodRule [

	self assert: ((ReFixtureForTest >> #methodInWrongProtocol) critiques anySatisfy: [ :each | each rule class = ReWrongProtocolRuleForTest ]).
	self assert: ((ReFixtureForTest >> #methodInRightProtocol) critiques noneSatisfy: [ :each | each rule class = ReWrongProtocolRuleForTest ])
]

{ #category : 'tests' }
ReCriticEngineTest >> testRewriteRuleTransformation [

	| critique |
	critique := (ReFixtureForTest >> #methodToRewrite) critiques detect: [ :each | each rule class = ReRewriteRuleForTest ].

	self assert: critique change class equals: ReAddMethodChange.
	self assert: (critique change source includesSubstring: '1 yourself').
	self deny: (critique change source includesSubstring: 'yourself yourself')
]
