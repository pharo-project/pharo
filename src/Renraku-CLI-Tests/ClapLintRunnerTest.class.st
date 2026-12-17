"
I check the lint command: how it reads its packages and rules, and the line it prints for a critique. I lint this package with its rule ReLintRunnerTestRule.
"
Class {
	#name : 'ClapLintRunnerTest',
	#superclass : 'TestCase',
	#instVars : [
		'context'
	],
	#category : 'Renraku-CLI-Tests',
	#package : 'Renraku-CLI-Tests'
}

{ #category : 'tests' }
ClapLintRunnerTest >> commandWith: arguments [

	context := ClapLintRunner commandSpecification activationWith: { 'lint' } , arguments.
	^ context command
]

{ #category : 'tests' }
ClapLintRunnerTest >> testCritiqueLineNamesPackageMethodLineAndRule [

	| command critique |
	command := self commandWith: #( 'Renraku-CLI-Tests' '--rules-from' 'Renraku-CLI-Tests' ).
	critique := command runner critiques detect: [ :each |
		            each sourceAnchor entity methodNode compiledMethod = (ReLintRunnerFixture >> #violation) ].
	self
		assert: (command describe: critique)
		equals: 'Renraku-CLI-Tests ReLintRunnerFixture>>#violation:3: Sends lintRunnerTestViolation'
]

{ #category : 'tests' }
ClapLintRunnerTest >> testEveryVisibleRuleWithoutRulesFrom [

	| runner |
	runner := (self commandWith: #( 'Renraku-CLI-Tests' )) runner.
	self assert: (runner rules includes: ReLintRunnerTestRule).
	self assert: (runner rules includes: ReGuardClauseRule)
]

{ #category : 'tests' }
ClapLintRunnerTest >> testPackagesByNameAndRegex [

	| runner |
	runner := (self commandWith: #( 'Renraku-CLI-Tests' 'Renraku-CLI$' )) runner.
	self assert: (runner packages collect: #name as: Set) equals: #( 'Renraku-CLI-Tests' 'Renraku-CLI' ) asSet
]

{ #category : 'tests' }
ClapLintRunnerTest >> testRulesFrom [

	| runner |
	runner := (self commandWith: #( 'Renraku-CLI-Tests' '--rules-from' 'Renraku-CLI-Tests' )) runner.
	self assert: runner rules asArray equals: { ReLintRunnerTestRule }
]
