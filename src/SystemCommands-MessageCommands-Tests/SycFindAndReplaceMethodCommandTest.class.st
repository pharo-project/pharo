Class {
	#name : 'SycFindAndReplaceMethodCommandTest',
	#superclass : 'TestCase',
	#category : 'SystemCommands-MessageCommands-Tests',
	#package : 'SystemCommands-MessageCommands-Tests'
}

{ #category : 'tests' }
SycFindAndReplaceMethodCommandTest >> testIsComplexRefactoring [

	self assert: SycFindAndReplaceMethodCommand new isComplexRefactoring
]

{ #category : 'tests' }
SycFindAndReplaceMethodCommandTest >> testPreviewDetectsChangesAndNoChanges [

	| cls cmd preview |
	cls := (Object << #SycFindAndReplaceTempTestClass
		slots: {};
		package: 'SystemCommands-MessageCommands-Tests') install.
	[
		cls compile: 'calculateSum ^ 10 + 20'.
		cls compile: 'calculateTotal ^ 10 + 20'.

		cmd := SycFindAndReplaceMethodCommand new.
		cmd originalMessage: (SycMessageDescription ofMethod: (cls >> #calculateSum)).
		cmd instVarNamed: #model put: (RBNamespace onEnvironment: (RBBrowserEnvironment new forClasses: { cls })).
		cmd instVarNamed: #refactoredClass put: cls.

		preview := SycRefactoringPreviewPresenter
			for: cmd
			scopes: { ClyClassScope of: cls in: ClyNavigationEnvironment currentImage }.
		self assert: preview existChanges.

		cls removeSelector: #calculateTotal.
		cmd instVarNamed: #model put: (RBNamespace onEnvironment: (RBBrowserEnvironment new forClasses: { cls })).
		preview := SycRefactoringPreviewPresenter
			for: cmd
			scopes: { ClyClassScope of: cls in: ClyNavigationEnvironment currentImage }.
		self deny: preview existChanges ]
		ensure: [ cls removeFromSystem ]
]
