Extension { #name : 'ClyCommand' }

{ #category : '*SystemCommands-RefactoringSupport' }
ClyCommand >> executeComplexRefactoring [

	"Same preview as the v1 path: apply the picked changes on OK, nothing on cancel."
	| submitDialog |
	submitDialog := SycRefactoringPreviewPresenter for: self scopes: self context refactoringScopes.
	submitDialog existChanges
		ifTrue: [
			submitDialog openDialog
				okAction: [
					submitDialog accept.
					self applyCommandResult ];
				cancelAction: [ :p | p beCancel ] ]
		ifFalse: [ submitDialog alert: 'There is no change produced by this refactoring' ].
	CmCommandAborted signal
]

{ #category : '*SystemCommands-RefactoringSupport' }
ClyCommand >> executeRefactoring [
	self asRefactorings do: [ :each | each execute ]
]

{ #category : '*SystemCommands-RefactoringSupport' }
ClyCommand >> isComplexRefactoring [
	^false
]
