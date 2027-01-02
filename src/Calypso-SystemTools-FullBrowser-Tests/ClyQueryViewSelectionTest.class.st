Class {
	#name : 'ClyQueryViewSelectionTest',
	#superclass : 'TestCase',
	#instVars : [
		'environment',
		'pane',
		'shownMethods',
		'selectionChanges',
		'method',
		'methodOfSameName',
		'otherMethod'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyQueryViewSelectionTest >> selectAutomatically: methods [

	pane initiateUIChangeBy: [ pane selection selectItemsWith: methods ]
]

{ #category : 'helpers' }
ClyQueryViewSelectionTest >> selectByHand: methods [

	pane table selectIndexes: (methods collect: [ :each | shownMethods identityIndexOf: each ])
]

{ #category : 'helpers' }
ClyQueryViewSelectionTest >> selectedMethods [

	^ pane selection actualObjects asArray
]

{ #category : 'running' }
ClyQueryViewSelectionTest >> setUp [

	| browser |
	super setUp.
	environment := ClyNavigationEnvironment overSystemEnvironment: ClySystemEnvironment currentImage.
	environment detachFromSystem.
	browser := ClyFullBrowserWithoutToolsStub new.
	browser navigationEnvironment: environment.
	browser plugins removeAll.

	method := ClyClass1FromP1Mock >> #tag1Method1.
	methodOfSameName := ClySubclassN1OfClass1FromP1Mock >> #tag1Method1.
	otherMethod := ClyClass1FromP1Mock >> #instanceSideVar2.

	pane := ClyQueryViewMorph for: browser.
	selectionChanges := 0.
	pane table onAnnouncement: FTSelectionChanged do: [ selectionChanges := selectionChanges + 1 ]
]

{ #category : 'helpers' }
ClyQueryViewSelectionTest >> show: methods [

	shownMethods := methods asOrderedCollection.
	pane showQuery: (ClyConstantQuery returning: shownMethods from: (ClyClassScope emptyIn: environment))
]

{ #category : 'running' }
ClyQueryViewSelectionTest >> tearDown [

	pane dataSource close.
	super tearDown
]

{ #category : 'tests - restoring' }
ClyQueryViewSelectionTest >> testAutomaticSelectionDoesNotReplaceTheUsersChoice [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	self selectAutomatically: { otherMethod }.
	self assert: self selectedMethods equals: { otherMethod }.

	self show: {
		method.
		otherMethod }.

	self assert: self selectedMethods equals: { method }
]

{ #category : 'tests - restoring' }
ClyQueryViewSelectionTest >> testDeselectionIsRemembered [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	self selectByHand: #(  ).

	self show: { method }.

	self assert: self selectedMethods isEmpty
]

{ #category : 'tests - restoring' }
ClyQueryViewSelectionTest >> testItemComesBackAfterItemsWithoutIt [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.

	self show: { otherMethod }.
	self show: {
		otherMethod.
		method }.

	self assert: self selectedMethods equals: { method }
]

{ #category : 'tests - restoring' }
ClyQueryViewSelectionTest >> testItemOfTheSameNameIsSelected [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	selectionChanges := 0.

	self show: {
		otherMethod.
		methodOfSameName }.

	self assert: self selectedMethods equals: { methodOfSameName }.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testItemSelectedByItsNameIsKeptWhenAnotherSelectedItemAppears [

	self show: {
		method.
		otherMethod }.
	self selectByHand: {
		method.
		otherMethod }.
	self show: { methodOfSameName }.
	selectionChanges := 0.

	self updateMethodsTo: {
		methodOfSameName.
		otherMethod }.

	self assert: self selectedMethods asSet equals: {
		methodOfSameName.
		otherMethod } asSet.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testItemSelectedByItsNameIsSelectedAgainWhenItReappears [

	self show: { method }.
	self selectByHand: { method }.
	self show: {
		methodOfSameName.
		otherMethod }.
	self updateMethodsTo: { otherMethod }.
	self assert: self selectedMethods isEmpty.
	selectionChanges := 0.

	self updateMethodsTo: {
		methodOfSameName.
		otherMethod }.

	self assert: self selectedMethods equals: { methodOfSameName }.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - never restoring' }
ClyQueryViewSelectionTest >> testNeverRestoringPaneKeepsItsSelectionWhenUpdated [

	pane neverRestoreSelection.
	self show: { method }.
	self selectByHand: { method }.

	self updateMethodsTo: {
		otherMethod.
		method }.

	self assert: self selectedMethods equals: { method }
]

{ #category : 'tests - never restoring' }
ClyQueryViewSelectionTest >> testNeverRestoringPaneShowsNewItemsWithoutSelection [

	pane neverRestoreSelection.
	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.

	self show: { method }.

	self assert: self selectedMethods isEmpty
]

{ #category : 'tests - restoring' }
ClyQueryViewSelectionTest >> testNothingIsSelectedWithoutAMatch [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	selectionChanges := 0.

	self show: { otherMethod }.

	self assert: self selectedMethods isEmpty.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testOneOfSeveralSelectedItemsIsSelectedAgainWhenItReappears [

	self show: {
		method.
		otherMethod }.
	self selectByHand: {
		method.
		otherMethod }.
	self updateMethodsTo: { otherMethod }.
	selectionChanges := 0.

	self updateMethodsTo: {
		method.
		otherMethod }.

	self assert: self selectedMethods asSet equals: {
		method.
		otherMethod } asSet.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testRemovedItemIsSelectedAgainWhenItReappears [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.

	self updateMethodsTo: { otherMethod }.
	self assert: self selectedMethods isEmpty.
	self updateMethodsTo: {
		otherMethod.
		method }.

	self assert: self selectedMethods equals: { method }
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testRemovingOneOfSeveralSelectedItemsIsSignalledOnce [

	self show: {
		method.
		otherMethod }.
	self selectByHand: {
		method.
		otherMethod }.
	selectionChanges := 0.

	self updateMethodsTo: { otherMethod }.
	self assert: self selectedMethods equals: { otherMethod }.
	self assert: selectionChanges equals: 1.

	"Another method is added. Nothing changes for the user, so nothing is announced"
	self updateMethodsTo: {
		ClyClass1FromP1Mock >> #superclassTag1Method.
		otherMethod }.
	self assert: self selectedMethods equals: { otherMethod }.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testRemovingTheSelectedItemIsSignalledOnce [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	selectionChanges := 0.

	self updateMethodsTo: { otherMethod }.

	self assert: self selectedMethods isEmpty.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testReplacingASelectedItemByAnotherIsSignalledOnce [
	"At the same time, a selected method is removed and another one comes back: the change is announced only once"

	self show: {
		method.
		otherMethod }.
	self selectByHand: {
		method.
		otherMethod }.
	self updateMethodsTo: { otherMethod }.
	selectionChanges := 0.

	self updateMethodsTo: { method }.

	self assert: self selectedMethods equals: { method }.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - restoring' }
ClyQueryViewSelectionTest >> testSameItemIsSelectedAgain [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	selectionChanges := 0.

	self show: {
		otherMethod.
		method }.

	self assert: self selectedMethods equals: { method }.
	self assert: selectionChanges equals: 1
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testUpdateDoesNotSelectAnItemOfTheSameName [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.

	self updateMethodsTo: {
		methodOfSameName.
		otherMethod }.

	self assert: self selectedMethods isEmpty
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testUpdateKeepsSeveralSelectedItemsSilently [

	self show: {
		method.
		otherMethod }.
	self selectByHand: {
		method.
		otherMethod }.
	selectionChanges := 0.

	self updateMethodsTo: {
		methodOfSameName.
		method.
		otherMethod }.

	self assert: self selectedMethods equals: {
		method.
		otherMethod }.
	self assert: selectionChanges equals: 0
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testUpdateKeepsTheAutomaticSelectionAfterADeselection [

	self show: {
		method.
		otherMethod }.
	self selectByHand: { method }.
	self selectByHand: #(  ).
	self selectAutomatically: { otherMethod }.
	selectionChanges := 0.

	self updateMethodsTo: {
		methodOfSameName.
		method.
		otherMethod }.

	self assert: self selectedMethods equals: { otherMethod }.
	self assert: selectionChanges equals: 0
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testUpdateKeepsTheItemSelectedByItsName [

	self show: { method }.
	self selectByHand: { method }.
	self show: { methodOfSameName }.
	selectionChanges := 0.

	self updateMethodsTo: {
		otherMethod.
		methodOfSameName }.

	self assert: self selectedMethods equals: { methodOfSameName }.
	self assert: selectionChanges equals: 0
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testUpdateKeepsTheItemSelectedByItsNameWithAnother [

	self show: {
		method.
		otherMethod }.
	self selectByHand: {
		method.
		otherMethod }.
	self show: {
		methodOfSameName.
		otherMethod }.
	self assert: self selectedMethods asSet equals: {
		methodOfSameName.
		otherMethod } asSet.
	selectionChanges := 0.

	self updateMethodsTo: {
		otherMethod.
		methodOfSameName }.

	self assert: self selectedMethods asSet equals: {
		methodOfSameName.
		otherMethod } asSet.
	self assert: selectionChanges equals: 0
]

{ #category : 'tests - updating' }
ClyQueryViewSelectionTest >> testUpdateKeepsTheSelectionSilently [

	self show: { method }.
	self selectByHand: { method }.
	selectionChanges := 0.

	self updateMethodsTo: {
		otherMethod.
		method }.

	self assert: self selectedMethods equals: { method }.
	self assert: selectionChanges equals: 0
]

{ #category : 'helpers' }
ClyQueryViewSelectionTest >> updateMethodsTo: methods [
	"Simulate that a method is added or removed while the user is looking at the list: the list must refresh"

	shownMethods
		removeAll;
		addAll: methods.
	pane update.
	pane dataSource runUpdate
]
