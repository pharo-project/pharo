"
I hold what the commands of the packages `SystemCommands-*` need to run a refactoring: the window that shows its changes and lets the user choose them (`SycRefactoringPreviewPresenter`), and the trait `TRefactoringCommandSupport`, which builds the refactoring model from the scope of the browser.

*Used by*: `Calypso-Commands` and the other packages `SystemCommands-*`. `Calypso-Commands` opens my preview, and I extend its class `ClyCommand`: we need each other.
"
Class {
	#name : 'ManifestSystemCommandsRefactoringSupport',
	#superclass : 'PackageManifest',
	#category : 'SystemCommands-RefactoringSupport-Manifest',
	#package : 'SystemCommands-RefactoringSupport',
	#tag : 'Manifest'
}
