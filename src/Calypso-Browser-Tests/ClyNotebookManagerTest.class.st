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
ClyNotebookManagerTest >> closeTab: aToolClass [

	browser tabManager closeTab: (self findBrowserTool: aToolClass) containerTab
]

{ #category : 'helpers' }
ClyNotebookManagerTest >> compile: aString [

	class compile: aString classified: 'accessing'.
	self updateBrowser
]

{ #category : 'running' }
ClyNotebookManagerTest >> runCase [
	"The UI process also updates and draws the browser. With a higher priority, I am not interrupted by it."

	| process priority |
	process := Processor activeProcess.
	priority := process priority.
	process priority: Processor userInterruptPriority.
	[ super runCase ] ensure: [ process priority: priority ]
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
ClyNotebookManagerTest >> testChangedMethodShowsItsNewSource [

	self compile: 'msg1 ^ 11'.

	self assertNumberOfTabs: 1 of: ClyMethodCodeEditorToolMorph.
	self assert: (self findBrowserTool: ClyMethodCodeEditorToolMorph) pendingText asString equals: 'msg1 ^ 11'
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClassDefinitionTabOpensAgainWhenAMethodIsAcceptedInIt [

	class class compile: 'msg1 ^ 1' classified: 'accessing'.
	self updateBrowser.

	{
		class.
		class class } do: [ :each |
			| tool |
			browser selectMethod: each >> #msg1.
			self selectTab: ClyClassDefinitionEditorToolMorph.
			tool := self findBrowserTool: ClyClassDefinitionEditorToolMorph.
			tool pendingText: 'msg3 ^ 3'.

			tool changesAccepted.
			self updateBrowser.
			self deny: (browser tabManager tools includes: tool).
			self assertSelectedTab: ClyMethodCodeEditorToolMorph.

			browser selectMethod: each >> #msg1.
			self assertNumberOfTabs: 1 of: ClyClassDefinitionEditorToolMorph.
			self assert:
				(browser tabManager tabMorph pages includes: (self findBrowserTool: ClyClassDefinitionEditorToolMorph) containerTab) ]
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedClassTabOpensAgainWhenAnotherMethodIsSelected [

	self closeTab: ClyRichTextClassCommentEditorToolMorph.
	self compile: 'msg2 ^ 22'.
	self assertNumberOfTabs: 0 of: ClyRichTextClassCommentEditorToolMorph.

	browser selectMethod: class >> #msg2.

	self assertNumberOfTabs: 1 of: ClyRichTextClassCommentEditorToolMorph.
	self assertSelectedTab: ClyMethodCodeEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedTabOpensAgainWhenAnotherMethodIsSelected [

	self closeTab: ClyMethodCodeEditorToolMorph.

	#( #msg2 #msg1 ) do: [ :selector |
		browser selectMethod: class >> selector.
		self assertNumberOfTabs: 1 of: ClyMethodCodeEditorToolMorph.
		self assertSelectedTab: ClyMethodCodeEditorToolMorph.
		self assert: (self findBrowserTool: ClyMethodCodeEditorToolMorph) editingMethod equals: class >> selector ]
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedTabOpensAgainWhenItsMethodIsAccepted [

	| tool |
	self closeTab: ClyMethodCodeEditorToolMorph.
	self selectTab: ClyMethodCreationToolMorph.
	tool := self findBrowserTool: ClyMethodCreationToolMorph.
	tool pendingText: 'msg1 ^ 11'.

	tool changesAccepted.
	self updateBrowser.

	self assertNumberOfTabs: 1 of: ClyMethodCodeEditorToolMorph.
	self assertSelectedTab: ClyMethodCodeEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedTabOpensAgainWhenItsMethodIsSelectedAgain [
	"A click on a selected method deselects it, and a second click selects it again"

	| table selectedRows |
	self closeTab: ClyMethodCodeEditorToolMorph.
	table := browser methodView table.
	selectedRows := table selectedIndexes.

	table selectIndexes: #(  ).
	self assertNumberOfTabs: 0 of: ClyMethodCodeEditorToolMorph.
	table selectIndexes: selectedRows.

	self assertNumberOfTabs: 1 of: ClyMethodCodeEditorToolMorph.
	self assertSelectedTab: ClyMethodCodeEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedTabOpensAgainWhenNavigatingBack [

	self selectTab: ClyRichTextClassCommentEditorToolMorph.
	self closeTab: ClyMethodCodeEditorToolMorph.

	browser navigateBack.

	self assertNumberOfTabs: 1 of: ClyMethodCodeEditorToolMorph.
	self assertSelectedTab: ClyMethodCodeEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedTabStaysClosedWhenOnlyAPackageIsSelected [

	self openBrowserWithPackageOnlySelected.
	self closeTab: ClyClassCreationToolMorph.

	browser rebuildToolsForChangedEnvironment.

	self assertNumberOfTabs: 0 of: ClyClassCreationToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testClosedTabStaysClosedWhenTheCodeChanges [

	| selectedTools |
	self closeTab: ClyMethodCodeEditorToolMorph.
	selectedTools := browser tabManager selectedTools.

	#( 'msg2 ^ 22' 'msg1 ^ 11' 'msg3 ^ 3' ) do: [ :source |
		self compile: source.
		self assertNumberOfTabs: 0 of: ClyMethodCodeEditorToolMorph.
		self assert: browser tabManager selectedTools equals: selectedTools ].

	class removeSelector: #msg2.
	self updateBrowser.
	self assertNumberOfTabs: 0 of: ClyMethodCodeEditorToolMorph.
	self assert: browser tabManager selectedTools equals: selectedTools
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabFollowsTheSelectedClass [

	browser selectClass: self class.

	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self assert: (self findBrowserTool: ClyMethodCreationToolMorph) methodClass equals: self class
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testMethodCreationTabFollowsTheSelectedClasses [
	"The tab proposes the selected classes for the new method"

	| tool |
	browser selectClass: self class.
	browser classSelection selectItemsWith: {
		self class.
		self class superclass }.
	self selectTab: ClyMethodCreationToolMorph.
	tool := self findBrowserTool: ClyMethodCreationToolMorph.

	browser classSelection selectItemsWith: { tool methodClass }.

	self assertNumberOfTabs: 1 of: ClyMethodCreationToolMorph.
	self deny: (browser tabManager tools includes: tool)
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
ClyNotebookManagerTest >> testRemovedMethodLosesItsTab [

	class removeSelector: #msg1.
	self updateBrowser.

	self assertNumberOfTabs: 0 of: ClyMethodCodeEditorToolMorph.
	self assertSelectedTab: ClyRichTextClassCommentEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenAClassSideMethodChanges [

	class class compile: 'msg1 ^ 1' classified: 'accessing'.
	self updateBrowser.
	browser selectMethod: class class >> #msg1.
	self selectTab: ClyClassDefinitionEditorToolMorph.
	self selectTab: ClyMethodCreationToolMorph.

	class class compile: 'msg2 ^ 2' classified: 'accessing'.
	self updateBrowser.

	self assertNumberOfTabs: 1 of: ClyClassDefinitionEditorToolMorph.
	self assertSelectedTab: ClyMethodCreationToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenAMethodChangesAfterATabWasClosed [

	| selectedTools |
	self selectTab: ClyClassDefinitionEditorToolMorph.
	browser selectMethod: class >> #msg2.
	self closeTab: ClyMethodCodeEditorToolMorph.
	selectedTools := browser tabManager selectedTools.

	self compile: 'msg1 ^ 11'.

	self assert: browser tabManager selectedTools equals: selectedTools
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenAMethodIsAdded [

	self selectTab: ClyRichTextClassCommentEditorToolMorph.

	self compile: 'msg3 ^ 3'.

	self assertSelectedTab: ClyRichTextClassCommentEditorToolMorph
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenTheEditedMethodIsRemoved [
	"Two methods are selected, so the browser opens a tab for the other one"

	| tool |
	browser methodView table selectIndexes: #( 1 2 ).
	self assertSelectedTab: ClyMethodCodeEditorToolMorph.
	tool := self findBrowserTool: ClyMethodCodeEditorToolMorph.
	tool pendingText: 'foo ^ 11'.

	class removeSelector: tool editingMethod selector.
	self updateBrowser.

	self assertNumberOfTabs: 2 of: ClyMethodCodeEditorToolMorph.
	self assert: browser tabManager selectedTools first identicalTo: tool.
	self assert: tool pendingText asString equals: 'foo ^ 11'
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenTheSelectedMethodIsRemoved [

	| tool |
	self selectTab: ClyMethodCreationToolMorph.
	tool := self findBrowserTool: ClyMethodCreationToolMorph.
	tool pendingText: 'msg3 ^ 3'.

	class removeSelector: #msg1.
	self updateBrowser.

	self assertNumberOfTabs: 0 of: ClyMethodCodeEditorToolMorph.
	self assert: browser tabManager selectedTools first identicalTo: tool.
	self assert: tool pendingText asString equals: 'msg3 ^ 3'
]

{ #category : 'tests' }
ClyNotebookManagerTest >> testSelectedTabStaysSelectedWhenTwoMethodsAreSelected [

	browser methodView table selectIndexes: #( 1 2 ).
	{
		ClyMethodCreationToolMorph.
		ClyRichTextClassCommentEditorToolMorph } do: [ :toolClass |
			self selectTab: toolClass.

			self compile: 'msg3 ^ 3'.
			self assertSelectedTab: toolClass.

			class removeSelector: #msg3.
			self updateBrowser.
			self assertSelectedTab: toolClass ]
]

{ #category : 'helpers' }
ClyNotebookManagerTest >> updateBrowser [
	"The browser updates itself later, in the UI process. I do it now."

	browser navigationViews do: [ :each | each dataSource runUpdate ]
]
