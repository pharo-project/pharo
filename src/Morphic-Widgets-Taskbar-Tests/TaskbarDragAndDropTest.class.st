"
I test the reordering of the buttons of the taskbar with the mouse.
I send real mouse and keyboard events to the hand of a world that is not displayed, and I run the step of the taskbar myself to control when it looks at the hand.
"
Class {
	#name : 'TaskbarDragAndDropTest',
	#superclass : 'TestCase',
	#instVars : [
		'world',
		'hand',
		'taskbar',
		'timeStamp',
		'maximumButtons'
	],
	#category : 'Morphic-Widgets-Taskbar-Tests-DragAndDrop',
	#package : 'Morphic-Widgets-Taskbar-Tests',
	#tag : 'DragAndDrop'
}

{ #category : 'helpers' }
TaskbarDragAndDropTest >> addWindows: anInteger [
	"Add windows named by their number in the world, each with its button. Then let the taskbar take its place at the bottom of the world."

	1 to: anInteger do: [ :index |
			| window |
			window := SystemWindow labelled: index asString.
			window bounds: (0 @ 100 extent: 200 @ 100).
			world addMorph: window ].
	taskbar updateTasks.
	world fullBounds.
	taskbar
		ownerChanged;
		fullBounds
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> buttonOf: aLabel [

	^ taskbar submorphs detect: [ :morph | (morph isKindOf: TaskbarItemMorph) and: [ morph model label asString = aLabel ] ]
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> drag: aLabel to: aPoint [

	self
		startDragging: aLabel;
		moveTo: aPoint.
	taskbar step.
	self releaseAt: aPoint.
	taskbar step
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> labels [

	^ taskbar orderedTasks collect: [ :task | task label asString ] as: Array
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> leftOf: aLabel [

	| button |
	button := self buttonOf: aLabel.
	^ button left + 10 @ button center y
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> moveTo: aPoint [

	timeStamp := timeStamp + 10.
	hand handleEvent: (MouseMoveEvent new
		 setType: #mouseMove
		 startPoint: hand position
		 endPoint: aPoint
		 trail: {  }
		 buttons: MouseButtonEvent redButton
		 hand: hand
		 stamp: timeStamp)
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> pressAt: aPoint [

	self sendMouse: #mouseDown at: aPoint buttons: MouseButtonEvent redButton
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> releaseAt: aPoint [

	self sendMouse: #mouseUp at: aPoint buttons: 0
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> rightOf: aLabel [

	| button |
	button := self buttonOf: aLabel.
	^ button right - 10 @ button center y
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> sendMouse: aType at: aPoint buttons: buttons [

	timeStamp := timeStamp + 10.
	hand handleEvent: (MouseButtonEvent new
		 setType: aType
		 position: aPoint
		 which: MouseButtonEvent redButton
		 buttons: buttons
		 hand: hand
		 stamp: timeStamp)
]

{ #category : 'running' }
TaskbarDragAndDropTest >> setUp [

	super setUp.
	timeStamp := 0.
	maximumButtons := TaskbarMorph maximumButtons.
	world := WorldMorph new.
	world extent: 800 @ 600.
	hand := HandMorph new.
	world
		addHand: hand;
		activeHand: hand.
	taskbar := TaskbarMorph new.
	world addMorph: taskbar.
	taskbar stopStepping
]

{ #category : 'helpers' }
TaskbarDragAndDropTest >> startDragging: aLabel [

	| start |
	start := (self buttonOf: aLabel) center.
	self
		pressAt: start;
		moveTo: start - (0 @ 12)
]

{ #category : 'running' }
TaskbarDragAndDropTest >> tearDown [

	TaskbarMorph maximumButtons: maximumButtons.
	super tearDown
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testButtonLooksPressedUntilTheClick [

	| button |
	self addWindows: 1.
	button := self buttonOf: '1'.
	button actionBlock: [ ].
	self pressAt: button center.
	self assert: button showSelectionFeedback.
	self releaseAt: button center.
	self deny: button showSelectionFeedback
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testButtonLooksPressedUntilTheDragStarts [

	| button |
	self addWindows: 1.
	button := self buttonOf: '1'.
	self pressAt: button center.
	self assert: button showSelectionFeedback.
	self moveTo: button center - (0 @ 12).
	self deny: button showSelectionFeedback
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testDropInTheWorldMovesTheTask [

	self addWindows: 5.
	self drag: '5' to: (self leftOf: '3') x @ 50.
	self assert: self labels equals: #( '1' '2' '5' '3' '4' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testDropOnAButtonMovesTheTask [

	self addWindows: 5.
	self drag: '1' to: (self rightOf: '4').
	self assert: self labels equals: #( '2' '3' '4' '1' '5' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testQuickSecondClickIsAClick [

	| clicks button |
	self addWindows: 1.
	clicks := 0.
	button := self buttonOf: '1'.
	button actionBlock: [ clicks := clicks + 1 ].
	2 timesRepeat: [
		self
			pressAt: button center;
			releaseAt: button center ].
	self assert: clicks equals: 2
]
