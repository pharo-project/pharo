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
	aStream
		nextPutAll: ''('' , self class name;
		nextPutAll: '')'''.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	aStream
		nextPutAll: ''('';
		nextPutAll: self class name;
		nextPutAll: '')''')
]

{ #category : 'tests' }
ReCascadedNextPutAllsRuleTest >> testAutoFixMiddleMessageInsideCascade [

	| method critiques rewritten |
	method := self generateMethod: 'storeOn: aStream
	aStream
		nextPutAll: ''('';
		nextPutAll: '' tint: '' , self class name;
		nextPutAll: '')'''.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	aStream
		nextPutAll: ''('';
		nextPutAll: '' tint: '';
		nextPutAll: self class name;
		nextPutAll: '')''')
]

{ #category : 'tests' }
ReCascadedNextPutAllsRuleTest >> testAutoFixOutsideCascade [

	| method critiques rewritten |
	method := self generateMethod: 'storeOn: aStream
	aStream nextPutAll: ''('' , self class name'.
	critiques := self myCritiquesOnMethod: method.
	self assert: critiques size equals: 1.
	critiques first sourceAnchor initializeEnitity: method.
	rewritten := critiques first change source.
	self
		assert: (OCParser parseMethod: rewritten)
		equals: (OCParser parseMethod: 'storeOn: aStream
	aStream
		nextPutAll: ''('';
		nextPutAll: self class name')
]
