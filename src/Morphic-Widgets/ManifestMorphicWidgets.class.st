"
I hold the widgets of Morphic: windows, dialogs, buttons, lists, menus, scroll bars, progress bars, and the themes that give their look.
I also hold Rubric, the text editor of Pharo, in the classes with the prefix `Rub`.
Most tools of Pharo are written with Spec2, which builds its interfaces with my widgets.

## Entry points

- `SystemWindow` and `StandardWindow` are windows inside the world. `DialogWindowMorph` is a dialog.
- `MorphicWidgetFactory` builds themed widgets and opens the usual dialogs.
- `MenuMorph` is a menu.
- `UITheme` gives the look of the widgets. `PharoLightTheme` and `PharoDarkTheme` are its two standard variants.
- `RubScrolledTextModel` is the model of a text editor with scroll bars, and `RubScrolledTextMorph` its view. `RubEditingArea` is the text area itself.

## Interactions with other packages

*Depends on*:
- `Morphic-Core`, for the morphs.
- `Text-Core`, `Text-Edition`, `Text-Scanning` and `Text-Diff`, for the texts.
- `Graphics-Fonts` and `Graphics-Icons`, for the fonts and the icons.
- `MenuRegistration`, for the menus declared with pragmas.
- `Tool-Base` and `Tools-CodeNavigation`, for the actions of the code editor.

*Used by*: `Spec2-Adapters-Morphic`, `Calypso-Browser`, `Morphic-Widgets-FastTable`, `Morphic-Desktop` and `Tool-Diff`.

*Must not depend on*: the desktop. An application that opens windows loads me without it.

## Extension points

- `UITheme` is subclassed to define a theme, with a `UIThemeColorConfigurator` for its colors. `DarkBlueTheme` is an example.
- `RubEditingMode` is subclassed to edit another kind of text, with its own menu and shortcuts.
- `RubParagraphDecorator` is subclassed to draw over or under a text. `Rubric-Styling` colors the code this way.
- `FindReplaceService` is subclassed to give the user interface of the search in a text. `Rubric-SpecFindReplaceDialog` does it.
"
Class {
	#name : 'ManifestMorphicWidgets',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Widgets-Manifest',
	#package : 'Morphic-Widgets',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMorphicWidgets class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #( #'Graphics-Files' #'System-Localization' #'Transcript-NonInteractive' #'Text-Edition' )
]

{ #category : 'code-critics' }
ManifestMorphicWidgets class >> ruleRBClassNameInSelectorRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'StringMorph class' #exampleManyStringMorphs #true)) #'2017-09-29T14:22:18.600353+02:00') )
]

{ #category : 'code-critics' }
ManifestMorphicWidgets class >> ruleRBRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'StringMorph class' #exampleManyStringMorphs #true)) #'2017-09-29T14:22:14.93688+02:00') )
]

{ #category : 'code-critics' }
ManifestMorphicWidgets class >> ruleRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'CircleMorph class' #example #true)) #'2021-11-23T21:02:44.097019+01:00') #(#(#RGMethodDefinition #(#'EllipseMorph class' #example #true)) #'2021-11-23T21:04:02.130492+01:00') #(#(#RGMethodDefinition #(#'CircleMorph class' #exampleBadExtent #true)) #'2021-11-23T21:05:37.844402+01:00') )
]
