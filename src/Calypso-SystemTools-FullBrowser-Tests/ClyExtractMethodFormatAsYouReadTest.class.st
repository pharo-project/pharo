Class {
	#name : 'ClyExtractMethodFormatAsYouReadTest',
	#superclass : 'TestCase',
	#instVars : [
		'factory',
		'browser',
		'formatterClass',
		'savedPolicy'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> assertBodyExtractedIn: anEditor [

	| sources |
	self selectBodyIn: anEditor.
	sources := (self extractSelectionOf: anEditor) collect: [ :each | (OCParser parseMethod: each) formattedCode ].
	self assert: sources asSortedCollection asArray equals: self expectedSources asArray
]

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> editorOn: aSourceString formatAsYouRead: aBoolean [
	"Open a browser on a method compiled from aSourceString and answer its method editor"

	| class |
	class := factory newClass.
	class compile: aSourceString.
	formatterClass formatAsYouReadPolicy: aBoolean.
	browser := ClyFullBrowserMorph openOnMethod: class >> #extractMethodRefactoringNotWorking.
	browser withTool: ClyMethodCodeEditorToolMorph do: [ :editor | ^ editor ].
	self fail: 'The browser has no method editor'
]

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> expectedSources [

	^ { 'extractMethodRefactoringNotWorking self extracted'.
		'extracted | a | a := nil ifNotNil: [ true ] ifNil: [ false ]. Transcript cr; show: a' }
		collect: [ :each | (OCParser parseMethod: each) formattedCode ]
		as: SortedCollection
]

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> extractSelectionOf: anEditor [
	"Answer the sources of the methods that the menu command would compile, without applying them"

	| refactoring |
	refactoring := (SycExtractMethodCommand new
		context: anEditor createCommandContext;
		yourself) asRefactorings first.
	refactoring
		setOption: #extractionClass toUse: [ :ref | ref methodClass realClass ];
		setOption: #methodName toUse: [ :methodName :ref | methodName selector: #extracted; yourself ].
	refactoring generateChanges.
	^ (refactoring changes changes collect: [ :change | change source ]) asSortedCollection asArray
]

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> formattedSource [

	^ (OCParser parseMethod: self unformattedSource) formattedCode
]

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> selectBodyIn: anEditor [

	| text |
	text := anEditor pendingText asString.
	anEditor textMorph setSelection: ((text indexOf: $|) to: text size)
]

{ #category : 'running' }
ClyExtractMethodFormatAsYouReadTest >> setUp [

	super setUp.
	factory := ClassFactoryForTestCase environment: self class environment.
	formatterClass := OCProgramNode formatterClass.
	savedPolicy := formatterClass formatAsYouReadPolicy
]

{ #category : 'running' }
ClyExtractMethodFormatAsYouReadTest >> tearDown [

	formatterClass ifNotNil: [ formatterClass formatAsYouReadPolicy: savedPolicy ].
	browser ifNotNil: [ browser window ifNotNil: [ :window | window delete ] ].
	factory ifNotNil: [ factory cleanUp ].
	super tearDown
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractAfterParenthesesRemovedByFormatting [

	| source editor text pos7 command mapped |
	source := 'extractMethodRefactoringNotWorking
	self log: (1+2).
	^ 3 + 7'.
	editor := self editorOn: source formatAsYouRead: true.
	text := editor pendingText asString.
	pos7 := text indexOf: $7.
	editor textMorph setSelection: (pos7 to: pos7).
	command := SycExtractMethodCommand new
		context: editor createCommandContext;
		yourself.
	mapped := command sourceIntervalFor: editor selectedTextInterval.
	self assert: (editor editingMethod sourceCode copyFrom: mapped first to: mapped last) equals: '7'
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractBodyOfAlreadyFormattedMethodWithFormatAsYouRead [
	"Control: formatting is active but does not move anything"

	| editor |
	editor := self editorOn: self formattedSource formatAsYouRead: true.
	self assert: editor pendingText asString equals: editor editingMethod sourceCode.
	self assertBodyExtractedIn: editor
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractBodyWithFormatAsYouRead [
	"See https://github.com/pharo-project/pharo/issues/11096"

	| editor |
	editor := self editorOn: self unformattedSource formatAsYouRead: true.
	"The bug needs a shown text that differs from the source of the method"
	self deny: editor pendingText asString equals: editor editingMethod sourceCode.
	self deny: editor hasUnacceptedEdits.
	[ self assertBodyExtractedIn: editor ]
		on: RBRefactoringError
		do: [ :error | self fail: 'Extract method refused the selection: ', error messageText ]
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractBodyWithoutFormatAsYouRead [
	"Control"

	| editor |
	editor := self editorOn: self unformattedSource formatAsYouRead: false.
	self assert: editor pendingText asString equals: editor editingMethod sourceCode.
	self assertBodyExtractedIn: editor
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractEmptySelectionUsesSourceNodeDirectly [

	| source editor text pos7 sources |
	source := 'extractMethodRefactoringNotWorking
	self log: (1+2).
	^ 3 + 7'.
	editor := self editorOn: source formatAsYouRead: true.
	text := editor pendingText asString.
	pos7 := text indexOf: $7.
	editor textMorph setSelection: (pos7 to: pos7 - 1).
	sources := (self extractSelectionOf: editor) collect: [ :each | (OCParser parseMethod: each) formattedCode ].
	self assert: (sources includes: (OCParser parseMethod: 'extracted ^ 7') formattedCode)
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractSendEndingInLiteralSpaceCharacter [

	| source editor text startIdx selection command mapped |
	source := 'extractMethodRefactoringNotWorking
	self log: (1+2).
	^ self printString , $  asString'.
	editor := self editorOn: source formatAsYouRead: true.
	text := editor pendingText asString.
	startIdx := text findString: '$ '.
	selection := startIdx to: startIdx + 1.
	editor textMorph setSelection: selection.
	command := SycExtractMethodCommand new
		context: editor createCommandContext;
		yourself.
	mapped := command sourceIntervalFor: editor selectedTextInterval.
	self assert: (editor editingMethod sourceCode copyFrom: mapped first to: mapped last) equals: '$ '
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testSourceIntervalMappingWithFormatAsYouRead [

	| editor command mapped selected |
	editor := self editorOn: self unformattedSource formatAsYouRead: true.
	self selectBodyIn: editor.
	selected := editor selectedTextInterval.
	command := SycExtractMethodCommand new
		context: editor createCommandContext;
		yourself.
	mapped := command sourceIntervalFor: selected.
	self assert: (editor editingMethod sourceCode copyFrom: mapped first to: mapped last)
		equals: (self unformattedSource copyFrom: (self unformattedSource indexOf: $|) to: self unformattedSource size)
]

{ #category : 'helpers' }
ClyExtractMethodFormatAsYouReadTest >> unformattedSource [

	^ 'extractMethodRefactoringNotWorking
	|a|
	a := nil ifNotNil: [ true ] ifNil: [ false ].
	Transcript cr; show: a'
]


{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testCommandPreservesRefactoringTraitSupport [

	self assert: (SycSourceCodeRefactoringCommand traits includes: TRefactoringCommandSupport).
	self assert: (SycSourceCodeRefactoringCommand canUnderstand: #executeRefactoring).
	self deny: (SycSourceCodeRefactoringCommand includesLocalSelector: #execute)
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testExtractParenthesizedExpressionWithoutParentheses [

	| source editor text startIdx selection command mapped |
	source := 'extractMethodRefactoringNotWorking

	^ 2 * (3 + 4).'.
	editor := self editorOn: source formatAsYouRead: true.
	text := editor pendingText asString.
	startIdx := text findString: '3 + 4'.
	selection := startIdx to: startIdx + 4.
	editor textMorph setSelection: selection.
	command := SycExtractMethodCommand new
		context: editor createCommandContext;
		yourself.
	mapped := command sourceIntervalFor: editor selectedTextInterval.
	self assert: (editor editingMethod sourceCode copyFrom: mapped first to: mapped last) equals: '3 + 4'
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testPartialSequenceSelectionIsRefused [

	| editor text startIdx command mapped |
	editor := self editorOn: self unformattedSource formatAsYouRead: true.
	text := editor pendingText asString.
	startIdx := text findString: 'nil ifNotNil:'.
	editor textMorph setSelection: (startIdx to: text size).
	command := SycExtractMethodCommand new
		context: editor createCommandContext;
		yourself.
	mapped := command sourceIntervalFor: editor selectedTextInterval.
	self assert: mapped isEmpty
]

{ #category : 'tests' }
ClyExtractMethodFormatAsYouReadTest >> testWhitespaceOnlySelectionBeforeReturnIsRefused [

	| source editor text tabIdx command mapped |
	source := 'extractMethodRefactoringNotWorking
	self log: (1+2).
	^ 3 + 7'.
	editor := self editorOn: source formatAsYouRead: true.
	text := editor pendingText asString.
	tabIdx := (text findString: '^') - 1.
	editor textMorph setSelection: (tabIdx to: tabIdx).
	command := SycExtractMethodCommand new
		context: editor createCommandContext;
		yourself.
	mapped := command sourceIntervalFor: editor selectedTextInterval.
	self assert: mapped isEmpty
]
