"
I test when ClyBrowseCoveringTestCaseCommand can run.
"
Class {
	#name : 'ClyBrowseCoveringTestCaseCommandTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemPlugins-SUnit-Queries-Tests',
	#package : 'Calypso-SystemPlugins-SUnit-Queries-Tests'
}

{ #category : 'tests' }
ClyBrowseCoveringTestCaseCommandTest >> testCanBeExecutedOnTestedClass [

	| item context |
	item := ClyBrowserItem named: 'ClyTestedClassMock' with: ClyTestedClassMock.
	item addProperty: (ClyTestedClassProperty coveringTestCase: ClyTestedClassMockTest).
	context := ClySystemBrowserContext new
		           selectedItems: { item };
		           yourself.

	self assert: (ClyBrowseCoveringTestCaseCommand new
		 context: context;
		 yourself) canBeExecuted
]

{ #category : 'tests' }
ClyBrowseCoveringTestCaseCommandTest >> testCannotBeExecutedWithoutSelection [

	| context |
	context := ClySystemBrowserContext new
		           selectedItems: #(  );
		           yourself.

	self deny: (ClyBrowseCoveringTestCaseCommand new
		 context: context;
		 yourself) canBeExecuted
]
