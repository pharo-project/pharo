Extension { #name : 'ClassTestCase' }

{ #category : '*Renraku' }
ClassTestCase >> assertValidLintRule: aLintRule [
	| runner |
	runner := ReSmalllintChecker new.
	runner
		rule: {aLintRule};
		environment: self targetClassEnvironment;
		run.
	self
		assert: (runner criticsOf: aLintRule) isEmpty
		description: [ aLintRule rationale ]
]

{ #category : '*Renraku' }
ClassTestCase >> targetClassEnvironment [
	^RBClassEnvironment class: self targetClass
]
