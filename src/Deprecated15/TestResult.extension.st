Extension { #name : 'TestResult' }

{ #category : '*Deprecated15' }
TestResult class >> historyAt: aTestCaseClass [

	self
		deprecated: 'Ask the test class: aTestCaseClass history'
		in: #Pharo15
		transformWith: '`@rcv historyAt: `@class' -> '`@class history'.
	^ aTestCaseClass history
]

{ #category : '*Deprecated15' }
TestResult class >> historyAt: aTestCaseClass put: aDictionary [

	self deprecated: 'Use recordStatus:of:, forgetStatusOf: or resetHistory of the test class' in: #Pharo15.
	aTestCaseClass history: aDictionary
]

{ #category : '*Deprecated15' }
TestResult class >> removeFromTestHistory: aSelector in: aTestCaseClass [

	self
		deprecated: 'Ask the test class: aTestCaseClass forgetStatusOf: aSelector'
		in: #Pharo15
		transformWith: '`@rcv removeFromTestHistory: `@selector in: `@class' -> '`@class forgetStatusOf: `@selector'.
	aTestCaseClass forgetStatusOf: aSelector
]

{ #category : '*Deprecated15' }
TestResult class >> updateTestHistoryFor: aTestCase status: aSymbol [

	self
		deprecated: 'Ask the test class: aTestCase class recordStatus: aSymbol of: aTestCase'
		in: #Pharo15
		transformWith: '`@rcv updateTestHistoryFor: `@test status: `@status' -> '`@test class recordStatus: `@status of: `@test'.
	aTestCase class recordStatus: aSymbol of: aTestCase
]
