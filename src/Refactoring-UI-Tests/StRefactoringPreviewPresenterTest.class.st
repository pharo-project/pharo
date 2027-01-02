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

    | changes renameChange methodChanges methodChange scope presenter |

    changes := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'testing'.

    renameChange := changes
        renameInstanceVariable: 'instVar'
        to: 'renamedVar'
        in: ReExampleWithTemporaries.

    methodChanges := ReChangeManager changeFactory
        compositeRefactoryChangeNamed: 'Update methods'.

    methodChange := methodChanges
        compile: 'getValue ^ renamedVar'
        in: ReExampleWithTemporaries.

    renameChange addChange: methodChanges.

    scope := RBClassEnvironment classes: { ReExampleWithTemporaries }.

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
