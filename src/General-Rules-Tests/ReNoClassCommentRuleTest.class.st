Class {
	#name : 'ReNoClassCommentRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Style',
	#package : 'General-Rules-Tests',
	#tag : 'Style'
}

{ #category : 'tests' }
ReNoClassCommentRuleTest >> testRule [

	self assert: (self myCritiquesOnClass: ReClassWithoutCommentFixture) size equals: 1
]

{ #category : 'tests' }
ReNoClassCommentRuleTest >> testRuleNotViolated [

	self assertEmpty: (self myCritiquesOnClass: ReAbstractRule)
]
