"
I test the mappings that `RePatternCodeRule` gives to its rules.
"
Class {
	#name : 'RePatternCodeRuleTest',
	#superclass : 'TestCase',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'tests' }
RePatternCodeRuleTest >> testFlattenedMappingsNamePatternsWithStrings [
	"Rules look the nodes matched by pattern variables up by their source, as in mappings at: '`#literal'"

	| mappings |
	(OCParser parseRewriteExpression: '`#literal + ``@argument')
		match: (OCParser parseExpression: '3 + x')
		onSuccess: [ :map | mappings := ReNodeMatchRule new flattenMatchMap: map ]
		onFailure: [ self fail ].

	self assert: (mappings at: '`#literal') value equals: 3.
	self assert: (mappings at: '``@argument') name equals: #x.
	self deny: (mappings keys anySatisfy: [ :each | each isSymbol ])
]
