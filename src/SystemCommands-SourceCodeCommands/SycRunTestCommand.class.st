"
Runs test.
"
Class {
	#name : 'SycRunTestCommand',
	#superclass : 'SycSourceCodeRefactoringCommand',
	#traits : 'TDebugTestsCommandSupport',
	#classTraits : 'TDebugTestsCommandSupport classTrait',
	#category : 'SystemCommands-SourceCodeCommands',
	#package : 'SystemCommands-SourceCodeCommands'
}

{ #category : 'converting' }
SycRunTestCommand >> asRefactorings [

	^ {  }
]

{ #category : 'testing' }
SycRunTestCommand >> canBeExecuted [

	^ self context isMethodSelected not and: [ self context isTestMethodSelected ]
]

{ #category : 'execution' }
SycRunTestCommand >> executeRefactoring [

	| selector testClasses suite |
	selector := self method selector.
	testClasses := self method methodClass isAbstract
					   ifTrue: [ self method methodClass allSubclasses ]
					   ifFalse: [ { self method methodClass } ].

	suite := TestSuite named: selector.
	testClasses do: [ :concreteClass | suite addTests: (concreteClass suiteForSelector: selector) tests ].
	self debugSuite: suite named: selector
]

{ #category : 'accessing' }
SycRunTestCommand >> name [
	^ 'Run test'
]

{ #category : 'accessing' }
SycRunTestCommand >> order [

	^ 1.4
]
