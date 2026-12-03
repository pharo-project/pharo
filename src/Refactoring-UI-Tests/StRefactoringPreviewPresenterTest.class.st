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
StRefactoringPreviewPresenterTest >> testVariableRenameDependentChangeCannotBeSelected [

    | changes renameChange methodChanges methodChange scope presenter selected |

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

    presenter selectChange: methodChange.
    selected := presenter instVarNamed: 'selectedChanges'.

    self assert: selected size equals: 1.
    self assert: selected first identicalTo: renameChange.
    self deny: (selected includes: methodChange).

    presenter deselectChange: renameChange.
    self assertEmpty: selected.

    presenter selectChange: renameChange.
    self assert: selected size equals: 1
]
