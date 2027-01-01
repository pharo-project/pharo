Class {
	#name : 'ReNotEliminationRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Optimization',
	#package : 'General-Rules-Tests',
	#tag : 'Optimization'
}

{ #category : 'tests' }
ReNotEliminationRuleTest >> testRuleWithEvaluator [

	self generateMethod: 'method (1 < 3) not'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReNotEliminationRuleTest >> testRuleWithIfTrue [

	self generateMethod: 'method true not ifTrue: [ true ] '.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReNotEliminationRuleTest >> testRuleWithIsNotEmpty [

	self generateMethod: 'isNotEmpty ^ self isEmpty not'.
	self assert: (self myCritiquesOnMethod: self class >> #isNotEmpty) size equals: 0
]

{ #category : 'tests' }
ReNotEliminationRuleTest >> testRuleWithSelect [

	self generateMethod: 'method: aCol aCol select: [ :elem | elem not] '.
	self assert: (self myCritiquesOnMethod: self class >> #method:) size equals: 1
]
