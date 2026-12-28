"
I test which tabs ClyNotebookManager shows, and which one is selected, when the code changes while a browser is open.
Each test opens a full browser on the method `msg1` of a temporary class.
"
Class {
	#name : 'ClyNotebookManagerTest',
	#superclass : 'ClyBrowserContextAbstractTest',
	#instVars : [
		'classFactory',
		'class'
	],
	#category : 'Calypso-Browser-Tests',
	#package : 'Calypso-Browser-Tests'
}

{ #category : 'helpers' }
ClyNotebookManagerTest >> assertNumberOfTabs: aNumber of: aToolClass [

	self assert: (browser tabManager tools count: [ :each | each class == aToolClass ]) equals: aNumber
]

{ #category : 'helpers' }
ClyNotebookManagerTest >> assertSelectedTab: aToolClass [

	self assert: (browser tabManager selectedTools collect: [ :each | each class ]) equals: { aToolClass }
]

{ #category : 'helpers' }
ClyNotebookManagerTest >> compile: aString [

	class compile: aString classified: 'accessing'.
	self updateBrowser
]

{ #category : 'private' }
ClyNotebookManagerTest >> performTest [
	"The UI process also updates the browser. With a higher priority, I am not interrupted by it."

	| process priority |
	process := Processor activeProcess.
	priority := process priority.
	process priority: Processor userInterruptPriority.
	[ super performTest ] ensure: [ process priority: priority ]
]

{ #category : 'helpers' }
ClyNotebookManagerTest >> selectTab: aToolClass [

	browser tabManager tabMorph page: (self findBrowserTool: aToolClass) containerTab
]

{ #category : 'running' }
ClyNotebookManagerTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment.
	class := classFactory newClass.
	#( 'msg1 ^ 1' 'msg2 ^ 2' ) do: [ :source | class compile: source classified: 'accessing' ].
	self deleteBrowser.
	browser := ClyFullBrowserMorph openOnMethod: class >> #msg1
]

{ #category : 'running' }
ClyNotebookManagerTest >> tearDown [
	"A window with unaccepted edits asks for a confirmation before it closes"

	(browser tabManager tools select: [ :each | each hasUnacceptedEdits ]) do: [ :each | each textMorph hasUnacceptedEdits: false ].
	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabFollowsTheSelectedClass [

	browser selectClass: self class.

	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self assert: (self findBrowserTool: ClyMethodCreationToolMorph) methodClass equals: self class
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabFollowsTheSelectedProtocol [

	class compile: 'msg3 ^ 3' classified: 'testing'.
	self updateBrowser.

	browser selectMethodGroupNamed: 'accessing'.
	self assert: (self findBrowserTool: ClyMethodCreationToolMorph) methodProtocol equals: 'accessing'.

	browser selectMethodGroupNamed: 'testing'.
	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self assert: (self findBrowserTool: ClyMethodCreationToolMorph) methodProtocol equals: 'testing'
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabIsKeptWhenItsMethodIsAccepted [

	| tool |
	self selectTab: ClyMethodCreationToolMorph.
	tool := self findBrowserTool: ClyMethodCreationToolMorph.
	tool pendingText: 'msg3 ^ 3'.

	tool changesAccepted.
	self updateBrowser.

	self assert: browser methodSelection lastSelectedItem name equals: #msg3.
	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self deny: (browser tabManager tools includes: tool).
	self assertSelectedTab: ClyMethodCodeEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabIsNotDuplicatedWhenAMethodChanges [

	self selectTab: ClyMethodCreationToolMorph.
	self selectTab: ClyMethodCodeEditorToolMorph.

	self compile: 'msg2 ^ 22'.

	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self assertSelectedTab: ClyMethodCodeEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabKeepsTypedTextWhenAMethodChanges [

	| tool |
	self selectTab: ClyMethodCreationToolMorph.
	tool := self findBrowserTool: ClyMethodCreationToolMorph.
	tool pendingText: 'msg3 ^ 3'.

	self compile: 'msg2 ^ 22'.

	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self assert: browser tabManager selectedTools first identicalTo: tool.
	self assert: tool pendingText asString equals: 'msg3 ^ 3'
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenAMethodIsAdded [

	self selectTab: ClyRichTextClassCommentEditorToolMorph.

	self compile: 'msg3 ^ 3'.

	self assertSelectedTab: ClyRichTextClassCommentEditorToolMorph
]

{ #category : 'helpers' }
ClyNotebookManagerTest >> updateBrowser [
	"The browser updates itself later, in the UI process. I do it now."

	browser navigationViews do: [ :each | each dataSource runUpdate ]
]
