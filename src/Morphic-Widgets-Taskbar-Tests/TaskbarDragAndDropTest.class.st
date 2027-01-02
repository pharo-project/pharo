"
I test the reordering of the buttons of the taskbar with the mouse.
I send real mouse and keyboard events to the hand of a world that is not displayed, and I run the step of the taskbar myself to control when it looks at the hand.
I make this world the active one, and my windows have their own icon, because I also run in images without a world or icons.
"
Class {
	#name : 'TaskbarDragAndDropTest',
	#superclass : 'TestCase',
	#instVars : [
		'world',
		'hand',
		'taskbar',
		'timeStamp',
		'maximumButtons',
		'previousActiveWorld'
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
			window := TaskbarTestWindow labelled: index asString.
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
	previousActiveWorld := ActiveWorld.
	world := WorldMorph new.
	world extent: 800 @ 600.
	hand := HandMorph new.
	world
		addHand: hand;
		activeHand: hand.
	ActiveWorld := world.
	taskbar := TaskbarMorph new.
	world addMorph: taskbar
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

	ActiveWorld := previousActiveWorld.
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
TaskbarDragAndDropTest >> testDragBetweenTwoStepsMovesTheTask [

	| target |
	self addWindows: 5.
	target := self rightOf: '4'.
	self
		startDragging: '1';
		moveTo: target;
		releaseAt: target.
	taskbar step.
	self assert: self labels equals: #( '2' '3' '4' '1' '5' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testDragGivesTheKeyboardFocusBack [

	| morph |
	self addWindows: 2.
	morph := Morph new.
	world addMorph: morph.
	hand newKeyboardFocus: morph.
	self drag: '1' to: (self rightOf: '2').
	self assert: hand keyboardFocus identicalTo: morph
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testDragWorksAfterAnErrorInAStep [
	"Morphic stops the stepping of a morph when its step fails."

	self addWindows: 2.
	self startDragging: '1'.
	taskbar stopStepping.
	self releaseAt: (self rightOf: '2').
	self startDragging: '2'.
	self assert: taskbar isStepping.
	self assert: self labels equals: #( '2' '1' )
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
TaskbarDragAndDropTest >> testDropOnTheSecondRowMovesTheTaskThere [

	world extent: 430 @ 600.
	self addWindows: 6.
	self assert: (self buttonOf: '5') top > (self buttonOf: '1') top.
	self drag: '1' to: (self rightOf: '5').
	self assert: self labels equals: #( '2' '3' '4' '5' '1' '6' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testDropWithHiddenTasksMovesTheTaskAmongTheVisibleOnes [

	TaskbarMorph maximumButtons: 3.
	self addWindows: 5.
	self drag: '5' to: (self leftOf: '3').
	self assert: self labels equals: #( '1' '2' '5' '3' '4' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testEscapeCancelsTheDrag [

	self addWindows: 5.
	self
		startDragging: '1';
		moveTo: (self rightOf: '4').
	taskbar step.
	hand handleEvent: (KeyboardEvent new
		 setType: #keyDown
		 buttons: 0
		 position: hand position
		 keyValue: Character escape asInteger
		 charCode: Character escape asInteger
		 hand: hand
		 stamp: timeStamp).
	self denyEmpty: taskbar submorphs.
	self assertEmpty: hand submorphs.
	taskbar step.
	self assert: self labels equals: #( '1' '2' '3' '4' '5' ).
	self assert: taskbar submorphs size equals: 5
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testIndicatorDoesNotMoveTheButtons [

	| bounds |
	world extent: 612 @ 600.
	self addWindows: 6.
	bounds := taskbar submorphs collect: [ :button | button bounds ].
	self
		startDragging: '1';
		moveTo: (self leftOf: '3').
	taskbar step.
	world fullBounds.
	self assert: taskbar submorphs size equals: 7.
	self assert: ((1 to: 6) collect: [ :index | (self buttonOf: index asString) bounds ]) equals: bounds
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testIndicatorStaysInPlaceWhenTheButtonsChange [

	| labels |
	self addWindows: 5.
	self
		startDragging: '1';
		moveTo: (self rightOf: '4').
	taskbar step.
	taskbar updateTaskButtons.
	taskbar step.
	world fullBounds.
	labels := (taskbar submorphs asSortedCollection: [ :first :second | first left <= second left ]) collect: [ :morph |
		          morph class = TaskbarItemMorph
			          ifTrue: [ morph model label asString ]
			          ifFalse: [ 'indicator' ] ].
	self assert: labels asArray equals: #( '1' '2' '3' '4' 'indicator' '5' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testMorphDroppedOnTheTaskbarStaysInTheWorld [

	| morph target |
	self addWindows: 1.
	morph := Morph new.
	target := (self buttonOf: '1') center.
	hand position: 100 @ 50.
	hand attachMorph: morph.
	self
		moveTo: target;
		releaseAt: target.
	self assert: morph owner identicalTo: world
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testQuickDropUsesThePositionOfTheDrop [

	| target |
	self addWindows: 5.
	target := self leftOf: '5'.
	self startDragging: '1'.
	taskbar step.
	self
		moveTo: (self rightOf: '2');
		moveTo: target;
		releaseAt: target.
	taskbar step.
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

{ #category : 'tests' }
TaskbarDragAndDropTest >> testReleaseCloseToTheStartDropsTheTask [

	| start |
	self addWindows: 2.
	start := (self buttonOf: '1') center.
	self
		startDragging: '1';
		releaseAt: start - (0 @ 3).
	self assertEmpty: hand submorphs.
	taskbar step.
	self assert: self labels equals: #( '1' '2' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testRenamedWindowDuringTheDragIsStillMoved [

	| target |
	self addWindows: 5.
	target := self rightOf: '4'.
	self startDragging: '1'.
	taskbar step.
	(self buttonOf: '1') model setLabel: 'Renamed'.
	taskbar updateTasks.
	self
		moveTo: target;
		releaseAt: target.
	taskbar step.
	self assert: self labels equals: #( '2' '3' '4' 'Renamed' '5' )
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testSlipDuringAClickIsStillAClick [

	| clicks button |
	self addWindows: 1.
	clicks := 0.
	button := self buttonOf: '1'.
	button actionBlock: [ clicks := clicks + 1 ].
	self
		pressAt: button center;
		moveTo: button center + (7 @ 0);
		releaseAt: button center + (7 @ 0).
	self assert: clicks equals: 1
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testTaskbarStepsOnlyDuringADrag [

	self addWindows: 2.
	self deny: taskbar isStepping.
	self startDragging: '1'.
	self assert: taskbar isStepping.
	self releaseAt: (self rightOf: '2').
	self assert: taskbar isStepping.
	taskbar step.
	self deny: taskbar isStepping
]

{ #category : 'tests' }
TaskbarDragAndDropTest >> testTwoDragsBetweenTwoStepsMoveBothTasks [

	self addWindows: 5.
	self
		startDragging: '1';
		releaseAt: (self rightOf: '4');
		startDragging: '5';
		releaseAt: (self leftOf: '2').
	taskbar step.
	self assert: self labels equals: #( '5' '2' '3' '4' '1' )
]
