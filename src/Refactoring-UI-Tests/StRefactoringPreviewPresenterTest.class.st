"
I test the display and selection of refactoring preview changes
"
Class {
	#name : 'StRefactoringPreviewPresenterTest',
	#superclass : 'TestCase',
	#category : 'Refactoring-UI-Tests-UI',
	#package : 'Refactoring-UI-Tests',
	#tag : 'UI'
}

{ #category : 'tests' }
StRefactoringPreviewPresenterTest >> testActiveScopeNotInTheScopesOfThePreview [

	| activeScope oldActiveScope changes change presenter |
	oldActiveScope := ScopesManager activeScope.
	activeScope := RBPackageEnvironment packageName: 'Kernel'.
	changes := ReChangeManager changeFactory compositeRefactoryChangeNamed: 'testing'.
	change := changes compile: 'newMethod ^ 1' in: ReChangeMock.
	[
		ScopesManager addScope: activeScope.
		ScopesManager activeScope: activeScope.
		presenter := StRefactoringPreviewPresenter withChanges: changes scopes: { (RBClassEnvironment classes: { ReChangeMock }) }.
		presenter updateGlobalActiveScope.

		self assert: (presenter isChangeSelected: change).
		self assert: ScopesManager activeScope equals: activeScope ] ensure: [
			ScopesManager removeScope: activeScope.
			ScopesManager activeScope: oldActiveScope ]
]

{ #category : 'tests' }
StRefactoringPreviewPresenterTest >> testVariableRenameDependentChangeCannotBeSelected [

    | changes renameChange methodChanges methodChange scope presenter |

    changes := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'testing'.

    renameChange := changes
        renameInstanceVariable: 'instVar'
        to: 'renamedVar'
        in: ReChangeMock.

    methodChanges := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'Update methods'.

    methodChange := methodChanges
        compile: 'getValue ^ renamedVar'
        in: ReChangeMock.

    renameChange addChange: methodChanges.

    scope := RBClassEnvironment classes: { ReChangeMock }.

    presenter := StRefactoringPreviewPresenter
        withChanges: changes
        scopes: { scope }.

    self assert: (presenter isChangeSelected: renameChange).
    self assert: (presenter isChangeChecked: methodChange).

    presenter toggleChange: methodChange included: false.
    self assert: (presenter isChangeChecked: methodChange).
    self deny: (presenter isChangeSelected: methodChange).

    presenter toggleChange: renameChange included: false.
    self deny: (presenter isChangeSelected: renameChange).
    self deny: (presenter isChangeChecked: methodChange).

    presenter toggleChange: methodChange included: true.
    self deny: (presenter isChangeSelected: methodChange).
    self deny: (presenter isChangeChecked: methodChange).

    presenter toggleChange: renameChange included: true.
    self assert: (presenter isChangeSelected: renameChange).
    self assert: (presenter isChangeChecked: methodChange).
    self deny: (presenter isChangeSelected: methodChange)
]
