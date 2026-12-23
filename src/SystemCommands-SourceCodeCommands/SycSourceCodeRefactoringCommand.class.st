Class {
	#name : 'SycSourceCodeRefactoringCommand',
	#superclass : 'SycSourceCodeCommand',
	#traits : 'TRefactoringCommandSupport',
	#classTraits : 'TRefactoringCommandSupport classTrait',
	#instVars : [
		'refactoringScopes'
	],
	#category : 'SystemCommands-SourceCodeCommands',
	#package : 'SystemCommands-SourceCodeCommands'
}

{ #category : 'converting' }
SycSourceCodeRefactoringCommand >> asRefactorings [
	self subclassResponsibility
]

{ #category : 'execution' }
SycSourceCodeRefactoringCommand >> executeRefactoring [

	^ self executeRefactoring: self asRefactorings
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> executeRefactoring: refactoring [

	[ refactoring first execute ]
		on: RBRefactoringError
		do: [ :e | self morphicUIManager alert: e messageText ]
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> indexOfNonSeparatorNumber: targetCount in: aString [

	| count |
	count := 0.
	1 to: aString size do: [ :index |
		(aString at: index) isSeparator ifFalse: [
			count := count + 1.
			count = targetCount ifTrue: [ ^ index ] ] ].
	^ nil
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> mapInterval: anInterval from: displayedText to: sourceText [
	"Map a selection interval from displayedText (for example when format-as-you-read
	is enabled) to the corresponding interval in sourceText by matching non-separator
	characters."

	| trimmedStart trimmedEnd firstNonWs lastNonWs startIndex endIndex |
	trimmedStart := anInterval first max: 1.
	trimmedEnd := anInterval last min: displayedText size.
	[ trimmedStart <= trimmedEnd and: [ (displayedText at: trimmedStart) isSeparator ] ]
		whileTrue: [ trimmedStart := trimmedStart + 1 ].
	[ trimmedEnd >= trimmedStart and: [ (displayedText at: trimmedEnd) isSeparator ] ]
		whileTrue: [ trimmedEnd := trimmedEnd - 1 ].
	trimmedStart > trimmedEnd ifTrue: [ ^ anInterval ].

	firstNonWs := self nonSeparatorCountIn: displayedText upTo: trimmedStart.
	lastNonWs := self nonSeparatorCountIn: displayedText upTo: trimmedEnd.
	startIndex := self indexOfNonSeparatorNumber: firstNonWs in: sourceText.
	endIndex := self indexOfNonSeparatorNumber: lastNonWs in: sourceText.
	(startIndex isNil or: [ endIndex isNil ]) ifTrue: [ ^ anInterval ].
	^ startIndex to: endIndex
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> nonSeparatorCountIn: aString upTo: anIndex [

	| count |
	count := 0.
	1 to: anIndex do: [ :index |
		(aString at: index) isSeparator ifFalse: [ count := count + 1 ] ].
	^ count
]

{ #category : 'execution' }
SycSourceCodeRefactoringCommand >> prepareFullExecution [

	refactoringScopes := self context refactoringScopes
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> sourceIntervalFor: anInterval [
	"Translate a selection interval from the editor's displayed text into the compiled
	method's sourceCode when format-as-you-read alters whitespace."

	| ctx displayedText sourceText |
	anInterval isEmpty ifTrue: [ ^ anInterval ].
	ctx := self context.
	(ctx isNil or: [ ctx hasUnacceptedEdits ]) ifTrue: [ ^ anInterval ].
	self method ifNil: [ ^ anInterval ].
	displayedText := ctx editor pendingText asString.
	sourceText := self method sourceCode.
	displayedText = sourceText ifTrue: [ ^ anInterval ].
	^ self mapInterval: anInterval from: displayedText to: sourceText
]
