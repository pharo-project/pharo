"
I am a command to extract setUp method and then replaces its occurrences
"
Class {
	#name : 'SycExtractSetUpCommand',
	#superclass : 'SycSourceCodeRefactoringCommand',
	#instVars : [
		'selectedTextInterval'
	],
	#category : 'SystemCommands-SourceCodeCommands',
	#package : 'SystemCommands-SourceCodeCommands'
}

{ #category : 'converting' }
SycExtractSetUpCommand >> asRefactorings [
	| selectedInterval refactoring |
	selectedInterval := selectedTextInterval ifEmpty: [
		                    self sourceNode sourceInterval ].
	selectedInterval := self sourceIntervalFor: selectedInterval.
	refactoring := RBExtractSetUpMethodAndOccurrences
		extract: selectedInterval
		from: self method selector
		in: self method origin.
	
	^ { refactoring }
]

{ #category : 'testing' }
SycExtractSetUpCommand >> canBeExecuted [

	^ self context isMethodSelected not and: [ self context isTestMethodSelected ]
]

{ #category : 'accessing' }
SycExtractSetUpCommand >> iconName [

	^ #restart
]

{ #category : 'accessing' }
SycExtractSetUpCommand >> name [

	^ 'Extract setUp'
]

{ #category : 'accessing' }
SycExtractSetUpCommand >> order [

	^ 1.4
]

{ #category : 'execution' }
SycExtractSetUpCommand >> prepareFullExecution [

	super prepareFullExecution.
	selectedTextInterval := self context selectedTextInterval
]
