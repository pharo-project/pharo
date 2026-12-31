"
I find the selector that the user means in a piece of code, from the selected text or the position of the cursor. An editor asks me when the user wants the senders or implementors of a selector.

`CNSelectorExtractor` does it, with `extractSelectorFromSelection:` and `extractSelectorFromAST:atPosition:`. Its class comment gives the rules for the ambiguous cases, such as a cascade.

*Depends on*: `AST-Core` only.

*Used by*: `Morphic-Widgets` and `Spec2-Code`, for their code editors.
"
Class {
	#name : 'ManifestToolsCodeNavigation',
	#superclass : 'PackageManifest',
	#category : 'Tools-CodeNavigation-Manifest',
	#package : 'Tools-CodeNavigation',
	#tag : 'Manifest'
}
