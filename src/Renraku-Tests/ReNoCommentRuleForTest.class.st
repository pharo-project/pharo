"
I am a rule on classes: I criticize the classes without a comment. I am disabled, and only the tests enable me.
"
Class {
	#name : 'ReNoCommentRuleForTest',
	#superclass : 'ReAbstractRule',
	#category : 'Renraku-Tests-Resources',
	#package : 'Renraku-Tests',
	#tag : 'Resources'
}

{ #category : 'testing - interest' }
ReNoCommentRuleForTest class >> checksClass [

	^ true
]

{ #category : 'manifest' }
ReNoCommentRuleForTest class >> enabledByDefault [

	^ false
]

{ #category : 'testing' }
ReNoCommentRuleForTest class >> isVisible [
	"Only my tests see me, when they enable me"

	^ self enabled
]

{ #category : 'accessing' }
ReNoCommentRuleForTest class >> ruleName [

	^ 'No comment, for tests'
]

{ #category : 'running' }
ReNoCommentRuleForTest >> basicCheck: aClass [

	^ aClass hasComment not
]
