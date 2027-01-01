"
I test `EntryCompletion`, the completion popup of a `RubTextFieldMorph`.

## Responsibility:

- Check how keys typed in the field reach the chooser of choices.

## Collaborators:

- `EntryCompletion`: the object under test.
- `RubTextFieldMorph`: the field that forwards its keystrokes to the completion.
- `IdentifierChooserMorph`: the popup listing the choices.

## Public API and Key Messages

- `testArrowDownInTheFieldSelectsTheFirstChoice`

```
EntryCompletionTest run: #testArrowDownInTheFieldSelectsTheFirstChoice
```
"
Class {
	#name : 'EntryCompletionTest',
	#superclass : 'MorphicTestCase',
	#instVars : [
		'field',
		'completion',
		'world'
	],
	#category : 'Morphic-Tests',
	#package : 'Morphic-Tests'
}

{ #category : 'helpers' }
EntryCompletionTest >> arrowDownEvent [

	^ KeyboardEvent new
		  setType: #keystroke
		  buttons: 0
		  position: 0 @ 0
		  keyValue: Character arrowDown asInteger
		  charCode: Character arrowDown asInteger
		  hand: world activeHand
		  stamp: 0
]

{ #category : 'helpers' }
EntryCompletionTest >> selectedChoice [

	^ completion chooser choiceMenus first selectedItem ifNotNil: [ :item | item contents asString ]
]

{ #category : 'running' }
EntryCompletionTest >> setUp [

	super setUp.
	"A world of the test only: the UI process draws the current world, and would draw the chooser while the test types in it."
	world := WorldMorph new.
	world extent: 1024 @ 768.
	completion := EntryCompletion new
		              dataSourceBlock: [ :text | #( 'pharo' 'spec' ) ];
		              filterBlock: [ :each :text | true ];
		              yourself.
	field := RubTextFieldMorph new.
	field entryCompletion: completion.
	field setText: 'p'.
	field openInWorld: world
]

{ #category : 'running' }
EntryCompletionTest >> tearDown [
	completion closeChooser.
	super tearDown
]

{ #category : 'tests' }
EntryCompletionTest >> testArrowDownInTheFieldSelectsTheFirstChoice [
	"While the chooser is open, the down arrow typed in the field moves into the list of choices"

	field openChooser.
	completion keystroke: self arrowDownEvent from: field.
	self assert: self selectedChoice equals: 'pharo'
]

{ #category : 'tests' }
EntryCompletionTest >> testChooserOpensAboveAFieldAtTheBottomOfTheUsableArea [
	"Below the field there is no room for the choices: the chooser opens above it, whole"

	| area |
	area := RealEstateAgent maximumUsableAreaInWorld: self currentWorld.
	field position: area left @ (area bottom - field height).
	field openChooser.
	self assert: completion chooser bottom <= field top.
	self assert: completion chooser top >= area top
]

{ #category : 'tests' }
EntryCompletionTest >> testChooserOpensBelowAFieldWithRoomBelow [

	| area |
	area := RealEstateAgent maximumUsableAreaInWorld: self currentWorld.
	field position: area topLeft.
	field openChooser.
	self assert: completion chooser top >= field bottom.
	self assert: completion chooser bottom <= area bottom
]

{ #category : 'tests' }
EntryCompletionTest >> testChooserOpensInTheWorldOfTheField [

	field openChooser.
	self assert: completion chooser world identicalTo: world
]
