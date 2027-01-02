Class {
	#name : 'ReCascadedNextPutAllsRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Coding Idiom Violation',
	#package : 'General-Rules-Tests',
	#tag : 'Coding Idiom Violation'
}

{ #category : 'tests' }
ReCascadedNextPutAllsRuleTest >> testAutoFixFirstMessageInsideCascade [

	| method critiques rewritten |
	method := self generateMethod: 'storeOn: aStream
	| a b c |
	aStream
		nextPutAll: a , b;
		nextPutAll: c'.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	| a b c |
	aStream
		nextPutAll: a;
		nextPutAll: b;
		nextPutAll: c')
]

{ #category : 'tests' }
ReCascadedNextPutAllsRuleTest >> testAutoFixLastMessageInsideCascade [

	| method critiques rewritten |
	method := self generateMethod: 'storeOn: aStream
	| a b c |
	aStream
		nextPutAll: a;
		nextPutAll: b , c'.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	| a b c |
	aStream
		nextPutAll: a;
		nextPutAll: b;
		nextPutAll: c')
]

{ #category : 'tests' }
ReCascadedNextPutAllsRuleTest >> testAutoFixMiddleMessageInsideCascade [

	| method critiques rewritten |
	method := self generateMethod: 'storeOn: aStream
	| a b c d |
	aStream
		nextPutAll: a;
		nextPutAll: b , c;
		nextPutAll: d'.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	| a b c d |
	aStream
		nextPutAll: a;
		nextPutAll: b;
		nextPutAll: c;
		nextPutAll: d')
]

{ #category : 'tests' }
ReCascadedNextPutAllsRuleTest >> testAutoFixOutsideCascade [

	| method critiques rewritten |
	method := self generateMethod: 'storeOn: aStream
	| a b |
	aStream nextPutAll: a , b'.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	| a b |
	aStream
		nextPutAll: a;
		nextPutAll: b')
]
