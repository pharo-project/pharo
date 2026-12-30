"
Unit tests verifying the = and hash contract on StartupAction.
"
Class {
	#name : 'StartupActionEqualityTest',
	#superclass : 'TestCase',
	#category : 'StartupPreferences-Tests-Utilities',
	#package : 'StartupPreferences-Tests',
	#tag : 'Utilities'
}

{ #category : 'tests' }
StartupActionEqualityTest >> testEqualStartupActionsShareHash [

	| implicitRunOnce explicitRunOnce different set |
	implicitRunOnce := StartupAction name: 'demo' code: '1 + 1'.
	explicitRunOnce := StartupAction name: 'demo' code: '1 + 1' runOnce: false.
	different := StartupAction name: 'demo' code: '1 + 1' runOnce: true.
	self assert: implicitRunOnce equals: explicitRunOnce.
	self assert: implicitRunOnce hash equals: explicitRunOnce hash.
	self deny: implicitRunOnce equals: different.
	set := Set with: implicitRunOnce.
	self assert: (set includes: explicitRunOnce)
]
