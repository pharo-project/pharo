"
I am a rule that rewrites nodes: I remove a repeated send of yourself. I am disabled, and only the tests enable me.
"
Class {
	#name : 'ReRewriteRuleForTest',
	#superclass : 'ReNodeRewriteRule',
	#category : 'Renraku-Tests-Resources',
	#package : 'Renraku-Tests',
	#tag : 'Resources'
}

{ #category : 'manifest' }
ReRewriteRuleForTest class >> enabledByDefault [

	^ false
]

{ #category : 'testing' }
ReRewriteRuleForTest class >> isVisible [
	"Only my tests see me, when they enable me"

	^ self enabled
]

{ #category : 'accessing' }
ReRewriteRuleForTest class >> ruleName [

	^ 'Repeated yourself, for tests'
]

{ #category : 'initialization' }
ReRewriteRuleForTest >> initialize [

	super initialize.
	self replace: '`@expr yourself yourself' with: '`@expr yourself'
]
