"
A WorldMorph is a special morph that represents the world.
It is a paste up and it holds active hand.

A World, the entire Smalltalk screen, is a PasteUpMorph.  A World responds true to #isWorld.
"
Class {
	#name : 'WorldMorph',
	#superclass : 'PasteUpMorph',
	#instVars : [
		'worldState',
		'zoomFactor'
	],
	#classVars : [
		'AllowDropFiles',
		'CursorOwnerWorld',
		'ExtraWorldList',
		'ExtraWorldListMutex',
		'LastScreenModeSelected'
	],
	#classInstVars : [
		'displayScaleFactor',
		'dropActionBlock',
		'dragActionBlock',
		'resizeActionBlock'
	],
	#category : 'Morphic-Core-Worlds',
	#package : 'Morphic-Core',
	#tag : 'Worlds'
}

{ #category : 'extra worlds' }
WorldMorph class >> addExtraWorld: aWorld [
	ExtraWorldListMutex critical: [
		ExtraWorldList := self extraWorldList copyWith: aWorld
	]
]

{ #category : 'accessing' }
WorldMorph class >> allowDropFiles [
	"If this option is set to false, the world morph will no longer be able to receive droped files. This help to protect private code while deploying an application."

	^ AllowDropFiles ifNil: [ AllowDropFiles := true ]
]

{ #category : 'accessing' }
WorldMorph class >> allowDropFiles: anObject [
	AllowDropFiles := anObject
]

{ #category : 'startup - shutdown' }
WorldMorph class >> cleanUp [
	self currentWorld cleanseOtherworldlySteppers
]

{ #category : 'extra worlds' }
WorldMorph class >> cursorOwnerWorld [
	^ CursorOwnerWorld ifNil: [ self currentWorld ]
]

{ #category : 'extra worlds' }
WorldMorph class >> cursorOwnerWorld: aWorld [

	CursorOwnerWorld := aWorld
]

{ #category : 'class initialization' }
WorldMorph class >> declareWorldGlobals [
	"Declare the World and ActiveWorld globals, empty until Morphic's initialization installs a world (installNewWorld). Code that names them then compiles before any world exists"

	#( #World #ActiveWorld ) do: [ :global | self environment at: global ifAbsentPut: [ nil ] ]
]

{ #category : 'setting' }
WorldMorph class >> defaultWorldColor [

	^ Color r: 0.937 g: 0.937 b: 0.937
]

{ #category : 'setting' }
WorldMorph class >> displayScaleFactor [

	^ displayScaleFactor ifNil: [ displayScaleFactor := 1 ]
]

{ #category : 'setting' }
WorldMorph class >> displayScaleFactor: aNumber [

	displayScaleFactor := aNumber
]

{ #category : 'settings' }
WorldMorph class >> displaySettingsOn: aBuilder [

	<systemsettings>
	(aBuilder setting: #displayFullscreen)
		label: 'Fullscreen mode';
		parentName: #desktopSettings;
		target: #WorldMorph;
		getSelector: #isFullscreen;
		setSelector: #fullscreen:;
		description: 'On platforms that support it, set fullscreen mode';
		defaultValue: false
]

{ #category : 'updating' }
WorldMorph class >> doOneCycle [
	"Cycle the main world, World, and not self currentWorld.
	currentWorld answers the global ActiveWorld first. Another process sets ActiveWorld: a test that sends events through the hand of a world of its own goes through #becomeActiveDuring:. Cycling currentWorld then makes the UI process cycle the test's world, running its events and alarms while the test also does.
	The real fix is to make the active world local to each process (a dynamic variable read by #currentWorld and set by #becomeActiveDuring: and WorldState>>#runLocalStepMethodsIn:). Until then ActiveWorld can still be left pointing at another process's world."

	WorldState doDrawCycleWith: [
		| extraWorldsToDraw |
		extraWorldsToDraw := ExtraWorldListMutex critical: [
			                     self extraWorldList ].
		extraWorldsToDraw do: [ :world | world doOneCycle ].

		(World isNotNil and: [
			 (extraWorldsToDraw includes: World) not ]) ifTrue: [
			World doOneCycle ] ]
]

{ #category : 'accessing' }
WorldMorph class >> dragActionBlock [

	^ dragActionBlock
]

{ #category : 'accessing' }
WorldMorph class >> dragActionBlock: aBlock [

	dragActionBlock := aBlock
]

{ #category : 'accessing' }
WorldMorph class >> dropActionBlock [

	^ dropActionBlock 
]

{ #category : 'accessing' }
WorldMorph class >> dropActionBlock: aBlock [

	dropActionBlock := aBlock
]

{ #category : 'execution' }
WorldMorph class >> executeDragBlockWith: aValue [

	self dragActionBlock ifNotNil: [ self dragActionBlock value: aValue ]
]

{ #category : 'execution' }
WorldMorph class >> executeDropBlockWith: aValue [

	self dropActionBlock ifNotNil: [ self dropActionBlock value: aValue ]
]

{ #category : 'execution' }
WorldMorph class >> executeResizeBlock [

	self resizeActionBlock ifNotNil: [ self resizeActionBlock value ]
]

{ #category : 'extra worlds' }
WorldMorph class >> extraWorldList [
	ExtraWorldList ifNil: [ ExtraWorldList := #() ].
	^ ExtraWorldList
]

{ #category : 'settings' }
WorldMorph class >> fullscreen: aBoolean [

	self class codeSupportAnnouncer announce:
		(FullscreenAnnouncement new fullscreen:
			 (LastScreenModeSelected := aBoolean))
]

{ #category : 'class initialization' }
WorldMorph class >> initialize [

	ExtraWorldListMutex := Semaphore forMutualExclusion.
	dropActionBlock := nil.
	dragActionBlock := nil.
	resizeActionBlock := nil.
	self declareWorldGlobals
]

{ #category : 'instance creation' }
WorldMorph class >> installNewWorld [
	"Create a world of my kind with its hand, and install it as World and ActiveWorld.
	Morphic's initialization does it once all of Pharo is loaded; loading Morphic never creates a world"

	| world hand |
	world := self new.
	hand := HandMorph new.
	world addHand: hand.
	world activeHand: hand.

	Smalltalk at: #World put: world.
	Smalltalk at: #ActiveWorld put: world.

	world viewBox: world bounds.

	world handsDo: [ :h | h initForEvents ].
	world borderWidth: 0.

	world displayWorldSafely.

	world cleanseOtherworldlySteppers.

	world worldState invalidate.

	hand targetOffset: 0 @ 0.
	^ world
]

{ #category : 'settings' }
WorldMorph class >> isFullscreen [

	^ LastScreenModeSelected ifNil: [ LastScreenModeSelected := false ]
]

{ #category : 'extra worlds' }
WorldMorph class >> removeExtraWorld: aWorld [
	ExtraWorldListMutex critical: [
		ExtraWorldList := self extraWorldList copyWithout: aWorld.
	].
	CursorOwnerWorld == aWorld ifTrue: [ CursorOwnerWorld := nil ]
]

{ #category : 'accessing' }
WorldMorph class >> resizeActionBlock [

	^ resizeActionBlock 
]

{ #category : 'accessing' }
WorldMorph class >> resizeActionBlock: aBlock [

	resizeActionBlock := aBlock
]

{ #category : 'settings' }
WorldMorph class >> toggleFullscreen [
	self fullscreen: self isFullscreen not
]

{ #category : 'setting' }
WorldMorph class >> zoomFactor [

	^ World zoomFactor
]

{ #category : 'setting' }
WorldMorph class >> zoomFactor: aValue [

	World zoomFactor: aValue
]

{ #category : 'setting' }
WorldMorph class >> zoomFactorSettingsOn: aBuilder [

	<systemsettings>
	(aBuilder pickOne: #zoomFactor)
		parentName: #appearance;
		order: 3;
		defaultValue: 1;
		label: 'Zoom factor';
		description: 'Specify zoom factor for UI elements. Bigger zooms in. Smaller zooms out.';
		target: self;
		domainValues: (#( 1 1.5 2 2.5 3 3.5 4 4.5 5 ) collect: [ :e | (e * 100) asInteger asString , '%' -> e ])
]

{ #category : 'operations' }
WorldMorph >> activateCursor: aCursor withMask: maskForm [

	worldState worldRenderer activateCursor: aCursor withMask: maskForm
]

{ #category : 'structure' }
WorldMorph >> activeHand [

	^ worldState activeHand
]

{ #category : 'world state' }
WorldMorph >> activeHand: aHandMorph [
	"Temporarily retained for old main event loops"
	worldState activeHand: aHandMorph
]

{ #category : 'accessing' }
WorldMorph >> actualScreenSize [

	^ self worldState worldRenderer actualScreenSize
]

{ #category : 'alarms - scheduler' }
WorldMorph >> addAlarm: aSelector withArguments: argArray for: aTarget at: scheduledTime [
	"Add a new alarm with the given set of parameters"
	worldState addAlarm: aSelector withArguments: argArray for: aTarget at: scheduledTime
]

{ #category : 'submorphs - add/remove' }
WorldMorph >> addAllMorphs: array [

	super addAllMorphs: array.
	array do: [ :m | m startSteppingSubmorphs ]
]

{ #category : 'world state' }
WorldMorph >> addHand: aHandMorph [
	"Add the given hand to the list of hands for this world."

	aHandMorph owner ifNotNil: [ aHandMorph owner removeHand: aHandMorph ].
	worldState addHand: aHandMorph.
	aHandMorph privateOwner: self
]

{ #category : 'events - root handler' }
WorldMorph >> addRootEventHandler: aMorphRootEventHandler [
	"Offer events to aMorphRootEventHandler before dispatching them, after the handlers I already have"

	self setProperty: #rootEventHandlers toValue: (self rootEventHandlers copyWith: aMorphRootEventHandler)
]

{ #category : 'submorphs - accessing' }
WorldMorph >> allMorphsDo: aBlock [
	"Enumerate all morphs in the world, including those held in hands."

	super allMorphsDo: aBlock.
	worldState handsReverseDo: [ :h | h allMorphsDo: aBlock ]
]

{ #category : 'accessing' }
WorldMorph >> announcer [
	WorldAnnouncer ifNil: [ WorldAnnouncer := Announcer new ].
	^ WorldAnnouncer
]

{ #category : 'cursor' }
WorldMorph >> beCursorOwner [
	self class cursorOwnerWorld: self
]

{ #category : 'initialization' }
WorldMorph >> becomeActiveDuring: aBlock [
	"Make the receiver the ActiveWorld during the evaluation of aBlock.
	Note that this method does deliberately *not* use #ensure: to prevent
	re-installation of the world on project switches."

	| priorWorld |
	priorWorld := ActiveWorld.
	ActiveWorld := self.
	aBlock
		on: Error
		do: [ :ex |
			ActiveWorld := priorWorld.
			ex pass ].
	ActiveWorld := priorWorld
]

{ #category : 'stepping' }
WorldMorph >> cleanseStepList [
	"Remove morphs from the step list that are not in this World."

	worldState cleanseStepListForWorld: self
]

{ #category : 'screenshot' }
WorldMorph >> copyRectangle: aRectangle into: aForm [

	^ worldState worldRenderer copyRectangle: aRectangle into: aForm
]

{ #category : 'cursor' }
WorldMorph >> currentCursor [
	^ worldState currentCursor
]

{ #category : 'cursor' }
WorldMorph >> currentCursor: aCursor [
	^ worldState currentCursor: aCursor
]

{ #category : 'world state' }
WorldMorph >> defaultWorldColor [
	^ self class defaultWorldColor
]

{ #category : 'deferred message' }
WorldMorph >> defer: aValuable [
	"aValuable will be executed in the next UI rendering cycle"
	worldState defer: aValuable
]

{ #category : 'menu & halo' }
WorldMorph >> deleteBalloonTarget: aMorph [
	"Delete the balloon help targeting the given morph"

	self handsDo: [ :h | h deleteBalloonTarget: aMorph ]
]

{ #category : 'accessing' }
WorldMorph >> depth [
	
	^ self worldState worldRenderer depth
]

{ #category : 'menu & halo' }
WorldMorph >> dispatchKeystroke: anEvent [
	"A keystroke was hit when no keyboard focus was set, so it is sent here to the world instead."

	"It was unhandled. Remember the keystroke."
	self lastKeystroke: anEvent keyString.
	super dispatchKeystroke: anEvent
]

{ #category : 'api' }
WorldMorph >> display [

	^ self worldState worldRenderer display
]

{ #category : 'accessing' }
WorldMorph >> displayArea [

	^ self worldState worldRenderer usableArea
]

{ #category : 'geometry' }
WorldMorph >> displayScaleFactor [

	^ self class displayScaleFactor
]

{ #category : 'world state' }
WorldMorph >> displayWorld [

	worldState displayWorld: self
]

{ #category : 'world state' }
WorldMorph >> displayWorldSafely [
	worldState displayWorldSafely: self
]

{ #category : 'world state' }
WorldMorph >> doOneCycle [
	self doOneCycleNow
]

{ #category : 'interaction loop' }
WorldMorph >> doOneCycleNow [
	"see the comment in doOneCycleNowFor:"
	worldState doOneCycleFor: self
]

{ #category : 'events - root handler' }
WorldMorph >> embedsWorldUnder: anEvent [
	"Answer whether anEvent is a mouse event over a world embedded in me"

	anEvent isMouse ifFalse: [ ^ false ].
	^ (self morphsAt: anEvent position) anySatisfy: [ :each | each isWorldMorph and: [ each ~~ self ] ]
]

{ #category : 'geometry' }
WorldMorph >> extent: aPoint [
	super extent: aPoint.
	worldState viewBox ifNotNil: [
		worldState invalidate ]
]

{ #category : 'project state' }
WorldMorph >> firstHand [
	^ worldState hands first
]

{ #category : 'geometry - testing' }
WorldMorph >> fullContainsPoint: pt [
	^bounds containsPoint: pt
]

{ #category : 'drawing' }
WorldMorph >> fullRepaintNeeded [

	worldState doFullRepaint
]

{ #category : 'event handling' }
WorldMorph >> fullscreenChanged: fullscreenAnnouncement [

	self worldState worldRenderer fullscreenMode: fullscreenAnnouncement fullscreen
]

{ #category : 'project state' }
WorldMorph >> hands [

	^ worldState hands
]

{ #category : 'project state' }
WorldMorph >> handsDo: aBlock [

	^  worldState handsDo: aBlock
]

{ #category : 'project state' }
WorldMorph >> handsReverseDo: aBlock [
	^ worldState handsReverseDo: aBlock
]

{ #category : 'initialization' }
WorldMorph >> initialize [

	worldState := WorldState new.
	super initialize.
	zoomFactor := 1.

	self class codeSupportAnnouncer weak when: FullscreenAnnouncement send: #fullscreenChanged: to: self
]

{ #category : 'change reporting' }
WorldMorph >> invalidRect: damageRect from: aMorph [
	"Clip damage reports to my bounds, since drawing is clipped to my bounds."

	worldState recordDamagedRect: (damageRect intersect: self bounds ifNone: [ ^ self ])
]

{ #category : 'cursor' }
WorldMorph >> isCursorOwner [
	^ self class cursorOwnerWorld == self
]

{ #category : 'world menu' }
WorldMorph >> isEasySelecting [
	"This is to isolate easySelection predicate.
	Selectors in holders make no sense so we are limiting easy
	selection to the worldMorph.
	It would also make sense in playfield so feel free to adjust this
	predicate. Selection can always be forced by using the shift
	before mouse down."
	^ worldState isEasySelecting
]

{ #category : 'project state' }
WorldMorph >> isStepping: aMorph [
	^ worldState isStepping: aMorph
]

{ #category : 'project state' }
WorldMorph >> isStepping: aMorph selector: aSelector [
	^ worldState isStepping: aMorph selector: aSelector
]

{ #category : 'classification' }
WorldMorph >> isWorldMorph [

	^ true
]

{ #category : 'project state' }
WorldMorph >> listOfSteppingMorphs [
	^ worldState listOfSteppingMorphs

"self currentWorld listOfSteppingMorphs"
]

{ #category : 'printing' }
WorldMorph >> printOn: aStream [
	"Reimplemented to add a tag showing that the receiver is currently functioning as a 'world', if it is"

	super printOn: aStream.
	aStream nextPutAll: ' [world]'
]

{ #category : 'private' }
WorldMorph >> privateMoveBy: delta [
	super privateMoveBy: delta
]

{ #category : 'events - processing' }
WorldMorph >> processEvent: anEvent focus: focusHolder clear: aBlock [
	"My hand gives me its events. Offer them to the root event handlers of the focus holder's world (me, or a world embedded in me), then send them to the focus holder, or dispatch them to my morphs"

	focusHolder ifNil: [ ^ self processEvent: anEvent ].
	((focusHolder world ifNil: [ self ]) rootEventHandlersTake: anEvent) ifTrue: [ ^ self ].
	^ anEvent hand sendFocusEvent: anEvent to: focusHolder clear: aBlock
]

{ #category : 'events - processing' }
WorldMorph >> processEvent: anEvent using: defaultDispatcher [
	"Offer anEvent to my root event handlers before dispatching it to my morphs. A mouse event over a world embedded in me is that world's: dispatching takes it there, and it offers it to its own handlers"

	(self rejectsEvent: anEvent) ifTrue: [ ^ #rejected ].
	((self embedsWorldUnder: anEvent) not and: [ self rootEventHandlersTake: anEvent ]) ifTrue: [ ^ self ].
	^ super processEvent: anEvent using: defaultDispatcher
]

{ #category : 'event handling' }
WorldMorph >> releaseCachedState [
	super releaseCachedState.
	self cleanseStepList
]

{ #category : 'alarms - scheduler' }
WorldMorph >> removeAlarm: aSelector for: aTarget [
	"Remove the alarm with the given selector"

	worldState removeAlarm: aSelector for: aTarget
]

{ #category : 'world state' }
WorldMorph >> removeHand: aHandMorph [
	"Remove the given hand from the list of hands for this world."

	(worldState hands includes: aHandMorph)
		ifFalse: [ ^ self ].
	aHandMorph dropMorphs.
	self invalidRect: aHandMorph fullBounds.
	worldState removeHand: aHandMorph
]

{ #category : 'events - root handler' }
WorldMorph >> removeRootEventHandler: aMorphRootEventHandler [

	self setProperty: #rootEventHandlers toValue: (self rootEventHandlers copyWithout: aMorphRootEventHandler)
]

{ #category : 'event handling' }
WorldMorph >> requestStopTextEditing [

	self worldState worldRenderer requestStopTextEditing
]

{ #category : 'event handling' }
WorldMorph >> requestTextEditingAt: aRectangle [

	self worldState worldRenderer requestTextEditingAt: aRectangle
]

{ #category : 'world state' }
WorldMorph >> restoreMorphicDisplay [

	worldState worldRenderer restoreMorphicDisplay
]

{ #category : 'events - root handler' }
WorldMorph >> rootEventHandlers [
	"Answer the handlers I offer events to before dispatching them, in the order they are asked"

	^ self valueOfProperty: #rootEventHandlers ifAbsent: [ #(  ) ]
]

{ #category : 'events - root handler' }
WorldMorph >> rootEventHandlersTake: anEvent [
	"Answer whether one of my handlers took anEvent"

	(self rootEventHandlers anySatisfy: [ :handler | handler handleEvent: anEvent in: self ]) ifFalse: [ ^ false ].
	anEvent wasHandled: true.
	^ true
]

{ #category : 'stepping' }
WorldMorph >> runLocalStepMethods [

	worldState runLocalStepMethodsIn: self
]

{ #category : 'stepping' }
WorldMorph >> runStepMethods [

	worldState runStepMethodsIn: self
]

{ #category : 'stepping' }
WorldMorph >> startStepping: aMorph [
	"Add the given morph to the step list. Do nothing if it is already being stepped."
	^self startStepping: aMorph at: Time millisecondClockValue selector: #stepAt: arguments: nil stepTime: nil
]

{ #category : 'stepping' }
WorldMorph >> startStepping: aMorph at: scheduledTime selector: aSelector arguments: args stepTime: stepTime [
	worldState startStepping: aMorph at: scheduledTime selector: aSelector arguments: args stepTime: stepTime
]

{ #category : 'stepping' }
WorldMorph >> step [
	owner ifNotNil: [ ^ self runLocalStepMethods ].
	^ super step
]

{ #category : 'project state' }
WorldMorph >> stepListSize [
	^ worldState stepListSize

"Transcript cr; show: self currentWorld stepListSize printString, ' items on steplist as of ', Date dateAndTimeNow printString"
]

{ #category : 'project state' }
WorldMorph >> steppingMorphsNotInWorld [
	| all |
	all := self allMorphs.
	^ self listOfSteppingMorphs reject: [ :m | all includes: m ]	"self currentWorld steppingMorphsNotInWorld do: [:m | m delete]"
]

{ #category : 'stepping' }
WorldMorph >> stopStepping: aMorph [
	"Remove the given morph from the step list."

	worldState stopStepping: aMorph
]

{ #category : 'stepping' }
WorldMorph >> stopStepping: aMorph selector: aSelector [
	"Remove the given morph from the step list."

	worldState stopStepping: aMorph selector: aSelector
]

{ #category : 'accessing' }
WorldMorph >> taskbarTasks [

	^ self submorphs
		  collect: [ :m | m taskbarTask ]
		  thenSelect: [ :m | m isNotNil ]
]

{ #category : 'world state' }
WorldMorph >> uiActivated [
	"Morphic became the active UI, with me as its current world"

	
]

{ #category : 'world state' }
WorldMorph >> uiDeactivated [
	"Morphic stopped being the active UI"

	
]

{ #category : 'copying' }
WorldMorph >> veryDeepCopyWith: deepCopier [
	"never copy the World"

	^ self
]

{ #category : 'project state' }
WorldMorph >> viewBox [

	^ worldState viewBox
]

{ #category : 'world state' }
WorldMorph >> viewBox: newViewBox [
	"I am now displayed within newViewBox; react."

	(self viewBox isNil or: [ self viewBox extent ~= newViewBox extent ])
		ifTrue: [ worldState invalidate ].

	super viewBox: newViewBox.
	worldState handsDo: [ :hand | hand releaseKeyboardFocus ].
	self fullRepaintNeeded
]

{ #category : 'event handling' }
WorldMorph >> wantsDropFiles: anEvent [
	"We check if the WorldMorph is configured to be able to receive droped files. During the deployment of an application this option might be disabled."

	^ self class allowDropFiles
]

{ #category : 'private' }
WorldMorph >> wantsDroppedMorph: aMorph event: evt [

	^ true
]

{ #category : 'menu & halo' }
WorldMorph >> wantsWindowEvent: anEvent [
	^ true
]

{ #category : 'structure' }
WorldMorph >> world [

	^self
]

{ #category : 'accessing' }
WorldMorph >> worldState [

	^ worldState
]

{ #category : 'accessing' }
WorldMorph >> worldState: anObject [

	worldState := anObject
]

{ #category : 'accessing' }
WorldMorph >> zoomFactor [

	^ zoomFactor
]

{ #category : 'accessing' }
WorldMorph >> zoomFactor: newScaleFactor [
	
	zoomFactor := newScaleFactor
]
