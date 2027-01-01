"
Themed synchronous taskbar. It does not use #step to poll the state of the windows but creates task buttons providing visual feedback as to whether a window is active or minimised (collapsed) plus a popup menu with options to restore, minimise, maximise and close the associated window. The task buttons can be reordered with a drag and drop (polled through #step). Optional (via settings) preview of the window while mouse is over a taskbar button.
"
Class {
	#name : 'TaskbarMorph',
	#superclass : 'Morph',
	#traits : 'TMorphicWidget',
	#classTraits : 'TMorphicWidget classTrait',
	#instVars : [
		'tasks',
		'orderedTasks',
		'dropIndicator',
		'dropTargetIndex',
		'lastDraggedTask'
	],
	#classVars : [
		'MaximumButtons',
		'ShowTaskbar',
		'ShowWindowPreview'
	],
	#category : 'Morphic-Widgets-Taskbar',
	#package : 'Morphic-Widgets-Taskbar'
}

{ #category : 'settings' }
TaskbarMorph class >> maximumButtons [
	^ MaximumButtons ifNil: [MaximumButtons := self maximumButtonsDefault]
]

{ #category : 'settings' }
TaskbarMorph class >> maximumButtons: anInteger [
	(anInteger isKindOf: Integer) ifFalse: [ ^ self ].
	anInteger > 0 ifFalse: [ ^ self ].
	MaximumButtons := anInteger
]

{ #category : 'settings' }
TaskbarMorph class >> maximumButtonsDefault [
	^100
]

{ #category : 'class initialization' }
TaskbarMorph class >> reset [
	<script>
	"Remove the taskbar and add a new one."

	(self currentWorld submorphs select: [:m | m isKindOf: self])
		do: [:tb | tb delete].
	self currentWorld createTaskbarIfNecessary
]

{ #category : 'settings' }
TaskbarMorph class >> showTaskbar [
	^ ShowTaskbar ifNil: [ShowTaskbar := true]
]

{ #category : 'settings' }
TaskbarMorph class >> showTaskbar: aBoolean [
	ShowTaskbar ~= aBoolean
		ifTrue: [ShowTaskbar := aBoolean.
			self showTaskbarPreferenceChanged]
]

{ #category : 'settings' }
TaskbarMorph class >> showTaskbarPreferenceChanged [
	"Add or remove the taskbar as appropriate.
	Delegate to the current World."

	self currentWorld showWorldTaskbar:  self showTaskbar
]

{ #category : 'settings' }
TaskbarMorph class >> showWindowPreview [
	^ ShowWindowPreview ifNil: [ShowWindowPreview := true]
]

{ #category : 'settings' }
TaskbarMorph class >> showWindowPreview: aBoolean [
	ShowWindowPreview := aBoolean
]

{ #category : 'settings' }
TaskbarMorph class >> taskbarSettingOn: aBuilder [

	<systemsettings>
	(aBuilder group: #showTaskbar)
		target: self;
		parentName: #morphic;
		label: 'Taskbar';
		isActive: true;
		description: 'Whether the world''s taskbar should be shown or not.';
		with: [
				(aBuilder setting: #showWindowPreview)
					label: 'Window preview';
					defaultValue: true;
					description:
						'Whether the world''s taskbar buttons should show previews of the associated window while the mouse is over them.'.
				(aBuilder setting: #maximumButtons)
					label: 'Maximum number of tasks to show';
					defaultValue: 100;
					description: 'By default, the value is ' , self maximumButtonsDefault printString ]
]

{ #category : 'menu' }
TaskbarMorph >> addTaskItemsFor: aMorph to: aMenu [
	"Add to the menu of aMorph's taskbar button the items that move its task"

	| moveSubmenu |
	moveSubmenu := self theme newMenuIn: self for: self.
	aMenu addLine.
	aMenu
		add: 'Move'
		iconFormSet: (self iconFormSetNamed: #blank)
		subMenu: moveSubmenu.
	moveSubmenu
		addToggle: 'Move left'
		target: self
		selector: #moveTaskLeftOf:
		getStateSelector: nil
		enablementSelector: [ self canMoveLeft: aMorph ]
		argumentList: { aMorph }.
	moveSubmenu
		addToggle: 'Move right'
		target: self
		selector: #moveTaskRightOf:
		getStateSelector: nil
		enablementSelector: [ self canMoveRight: aMorph ]
		argumentList: { aMorph }
]

{ #category : 'taskbar' }
TaskbarMorph >> buttonForMorph: aMorph [
	"Answer the button corresonding to the given
	morph or nil if none."

	|index|
	index := (self orderedTasks collect: [:t | t morph]) indexOf: aMorph.
	^index = 0 ifTrue: [nil] ifFalse: [self submorphs at: index ifAbsent: []]
]

{ #category : 'taskbar' }
TaskbarMorph >> canMoveLeft: task [

 ^ ((self orderedTasks first morph) ~= task)
]

{ #category : 'taskbar' }
TaskbarMorph >> canMoveRight: task [

 ^ ((self orderedTasks last morph) ~= task)
]

{ #category : 'drawing' }
TaskbarMorph >> clipSubmorphs [

	^ true
]

{ #category : 'change reporting' }
TaskbarMorph >> displayExtentChanged [

	self updateBounds
]

{ #category : 'drag and drop' }
TaskbarMorph >> dropIndicatorIndexForX: xPosition [
	"Answer the submorph index before which to place the drop indicator,
	based on mouseX compared to button positions. Ignores y-position."

	| buttons |
	buttons := self submorphs reject: [ :morph | morph = dropIndicator ].

	buttons ifEmpty: [ ^ 1 ].

	buttons doWithIndex: [ :button :index | xPosition < button center x ifTrue: [ ^ index ] ].

	^ buttons size + 1
]

{ #category : 'private - accessing' }
TaskbarMorph >> edgeToAdhereTo [
	"Must implement. Answer #bottom."

	^#bottom
]

{ #category : 'event handling' }
TaskbarMorph >> handlesMouseDown: evt [
	"Best to say we will to avoid being grabbed."

	^true
]

{ #category : 'taskbar' }
TaskbarMorph >> indicateModalChildForMorph: aMorph [
	"Flash the button corresonding to the given morph ."

	(self buttonForMorph: aMorph) ifNotNil: [:b |
		b indicateModalChild]
]

{ #category : 'initialization' }
TaskbarMorph >> initialize [
	"Initialize the receiver."

	super initialize.
	self
		initializeLayout;
		initializeAppearance;
		dropEnabled: true;
		tasks: #();
		orderedTasks: OrderedCollection new
]

{ #category : 'initialization' }
TaskbarMorph >> initializeAppearance [
	"Initialize the appearance."

	self
		color: (self theme textColor alpha: 0.3);
		fillStyle: (self theme taskbarFillStyleFor: self)
]

{ #category : 'initialization' }
TaskbarMorph >> initializeLayout [
	"Initialize the layout."

	self
		changeTableLayout;
		layoutInset: (Margin left: 0 top: 2 right: 0 bottom: 0);
		cellInset: 2;
		listDirection: #leftToRight;
		wrapDirection: #topToBottom;
		hResizing: #spaceFill;
		vResizing: #shrinkWrap;
		extent: self minimumExtent
]

{ #category : 'initialization' }
TaskbarMorph >> intoWorld: aWorld [
	"Stick to the bottom left now."

	self
		setToAdhereToEdge: #bottomLeft;
		updateBounds.
	super intoWorld: aWorld
]

{ #category : 'testing' }
TaskbarMorph >> isAdheringToBottom [
	"Must implement. Answer true."

	^true
]

{ #category : 'testing' }
TaskbarMorph >> isDockingBar [
	"Answer yes so we get updated when the Display is resized."

	^true
]

{ #category : 'testing' }
TaskbarMorph >> isTaskbar [
	"Answer true."

	^true
]

{ #category : 'geometry' }
TaskbarMorph >> minimumExtent [
	"Answer the minimum extent."

	^40@25
]

{ #category : 'wiw support' }
TaskbarMorph >> morphicLayerNumber [
	"Helpful for ensuring some morphs always appear in front of or
	behind others. Smaller numbers are in front"

	^11
]

{ #category : 'taskbar' }
TaskbarMorph >> move: task withOffset: offset [

	| currentTaskIndex newOrderedTasks newTaskIndex currentOrderedTasks |
	currentOrderedTasks := self orderedTasks.
	currentTaskIndex := currentOrderedTasks indexOf: task .
	(currentTaskIndex = 0 ) ifTrue: [ ^ nil ].
	newOrderedTasks := currentOrderedTasks copy.
	newOrderedTasks removeAt: currentTaskIndex.
	newTaskIndex := ((currentTaskIndex + offset) clampBetween: 1 and: (self orderedTasks size)) .
	newOrderedTasks add: task beforeIndex: newTaskIndex.
	self orderedTasks: newOrderedTasks.
	^ self updateTaskButtons
]

{ #category : 'taskbar' }
TaskbarMorph >> moveTask: aTask toIndex: targetIndex [
	"Move aTask to the given index in orderedTasks. Used by drag-and-drop."

	| currentIndex newOrderedTasks adjustedIndex |
	currentIndex := self orderedTasks indexOf: aTask.

	(currentIndex = 0 or: [ currentIndex = targetIndex ]) ifTrue: [ ^ self ].

	newOrderedTasks := self orderedTasks copy.

	newOrderedTasks removeAt: currentIndex.

	adjustedIndex := targetIndex > currentIndex
		                 ifTrue: [ targetIndex - 1 ]
		                 ifFalse: [ targetIndex ].

	newOrderedTasks add: aTask beforeIndex: (adjustedIndex clampBetween: 1 and: newOrderedTasks size + 1).

	self
		orderedTasks: newOrderedTasks;
		updateTaskButtons
]

{ #category : 'taskbar' }
TaskbarMorph >> moveTaskLeftOf: aMorph [

	self moveTaskOf: aMorph by: -1
]

{ #category : 'taskbar' }
TaskbarMorph >> moveTaskOf: aMorph by: offset [
	"Move the task of aMorph by offset positions (negative: to the left)"

	self updateTasks.
	(self taskOf: aMorph) ifNotNil: [ :task | self move: task withOffset: offset ]
]

{ #category : 'taskbar' }
TaskbarMorph >> moveTaskRightOf: aMorph [

	self moveTaskOf: aMorph by: 1
]

{ #category : 'accessing' }
TaskbarMorph >> orderedTasks [
	"Answer the value of orderedTasks"

	^ orderedTasks
]

{ #category : 'accessing' }
TaskbarMorph >> orderedTasks: anObject [
	"Set the value of orderedTasks"

	orderedTasks := anObject
]

{ #category : 'change reporting' }
TaskbarMorph >> ownerChanged [
	"The receiver's owner has changed its layout.
	Since this method is called synchronously in the
	ui, delete the receiver if there are any excpetions."

	self owner ifNil: [^self].
	[self updateBounds.
	self updateTasks]
		on: Exception
		do: [:ex | self delete. ex pass].
	super ownerChanged
]

{ #category : 'events - processing' }
TaskbarMorph >> rejectsEvent: anEvent [
	(anEvent isMouse and: [ anEvent isMouseDown ]) ifTrue: [ ^ (self submorphs anySatisfy: [ :each | each containsPoint: anEvent cursorPoint ]) not ].

	^ super rejectsEvent: anEvent
]

{ #category : 'drag and drop' }
TaskbarMorph >> removeDropIndicator [
	"Remove the drop indicator bar."

	dropIndicator ifNotNil: [ :ind | ind delete ].
	dropIndicator := nil.
	dropTargetIndex := nil
]

{ #category : 'taskbar' }
TaskbarMorph >> removeFromWorld [
	"Delete the receiver from its world after restoring minimized tasks.
	Collapse those that were minimized after removal.
	Turn window animation off for the duration."

	| mins |
	mins := self tasks select: [ :t | t isMinimized ].
	mins do: [ :t |
			t morph
				restore;
				resetCollapsedFrame ].
	self delete.
	mins do: [ :t | t morph minimize ]
]

{ #category : 'drag and drop' }
TaskbarMorph >> showDropIndicatorAfterIndex: anInteger [
	"Show a thin vertical bar after the button at the given submorph index."

	| buttonHeight |
	self removeDropIndicator.
	self submorphs ifEmpty: [ ^ self ].
	buttonHeight := self submorphs first height.
	dropIndicator := Morph new
		                 color: (self theme taskbarItemLabelColorForExpanded: self);
		                 extent: 4 @ buttonHeight;
		                 yourself.
	dropTargetIndex := anInteger + 1.
	self addMorph: dropIndicator asElementNumber: dropTargetIndex
]

{ #category : 'settings' }
TaskbarMorph >> showWindowPreview [
	^ self class showWindowPreview
]

{ #category : 'stepping and presenter' }
TaskbarMorph >> step [
	"If the hand is dragging a TaskbarTask, update the drop indicator.	When the drag ends, perform the move. We do not do it by overriding a drop event handling of the taskbar because we want to still apply the moving of the task if it's in the world above the bar."

	| hand task indicatorIndex |
	self world ifNil: [ ^ self ].
	hand := self world activeHand ifNil: [ ^ self ].

	task := self taskBeingDraggedBy: hand.

	task ifNil: [
			| targetIndex |
			targetIndex := dropTargetIndex.
			self removeDropIndicator.
			(lastDraggedTask isNotNil and: [ targetIndex isNotNil ]) ifTrue: [ self moveTask: lastDraggedTask toIndex: targetIndex ].
			lastDraggedTask := nil.
			^ self ].

	self submorphs ifEmpty: [ ^ self ].
	lastDraggedTask := task.
	indicatorIndex := self dropIndicatorIndexForX: hand cursorPoint x.
	indicatorIndex = dropTargetIndex ifTrue: [ ^ self ].
	self showDropIndicatorAfterIndex: indicatorIndex - 1

]

{ #category : 'stepping and presenter' }
TaskbarMorph >> stepTime [
	^ 50
]

{ #category : 'drag and drop' }
TaskbarMorph >> taskBeingDraggedBy: aHand [
	"Answer the TaskbarTask dragged by the given hand, or nil if the hand is not dragging a task.
	 We check that the morph carried by the hand is a TransferMorph because the hand can also carry morphs that do not understand #passenger, like a window being dragged."

	| draggedMorph |
	draggedMorph := aHand submorphs
		                detect: [ :morph | morph isTransferMorph and: [ morph passenger isKindOf: TaskbarTask ] ]
		                ifNone: [ ^ nil ].
	^ draggedMorph passenger

]

{ #category : 'taskbar' }
TaskbarMorph >> taskButtonOf: aMorph [
	"Answer the task button of the given morph or nil if none."

	^self submorphs detect: [:t | t model = aMorph] ifNone: []
]

{ #category : 'taskbar' }
TaskbarMorph >> taskOf: aMorph [
	"Answer the task of the given morph or nil if none."

	^self orderedTasks detect: [:t | t morph = aMorph] ifNone: []
]

{ #category : 'accessing' }
TaskbarMorph >> tasks [
	"Answer the value of tasks"

	^ tasks
]

{ #category : 'accessing' }
TaskbarMorph >> tasks: anObject [
	"Set the value of tasks"

	tasks := anObject
]

{ #category : 'theme' }
TaskbarMorph >> themeChanged [
	"The theme has changed. Update our appearance."

	self initializeAppearance.
	self removeAllMorphs.
	super themeChanged.
	self updateTaskButtons
]

{ #category : 'private - layout' }
TaskbarMorph >> updateBounds [
	"Update the receiver's bounds to fill the world."

	self
		width: self owner width;
		snapToEdgeIfAppropriate
]

{ #category : 'private' }
TaskbarMorph >> updateOrderedTasksFrom: tasksThatShouldBeUpdated [
	| deadTasks |
	deadTasks := OrderedCollection new.
	self orderedTasks
		do: [ :aTaskbarTask |
			tasksThatShouldBeUpdated
				detect:
					[ :aTaskThatShouldBeUpdated | aTaskThatShouldBeUpdated morph = aTaskbarTask morph ]
				ifFound: [ :foundTask | tasksThatShouldBeUpdated remove: foundTask ]
				ifNone: [ deadTasks add: aTaskbarTask ] ].
	(deadTasks isEmpty and: [ tasksThatShouldBeUpdated isEmpty ])
		ifTrue: [ ^ self ].
	self orderedTasks: (self orderedTasks
		removeAll: deadTasks;
		addAll: tasksThatShouldBeUpdated;
		yourself)
]

{ #category : 'private' }
TaskbarMorph >> updateTaskButtons [
	"Make buttons for the ordered tasks."

	| oldButtons size |
	oldButtons := self submorphs reject: [ :morph | morph = dropIndicator ].
	self removeAllMorphs.
	self defer: [ oldButtons do: [ :b | b model: nil ] ]. "release dependency after event handling"

	size := self orderedTasks size.
	(self orderedTasks copyFrom: (size - self class maximumButtons + 1 max: 1) to: size) do: [ :t |
			| button |
			button := t taskbarButtonFor: self.
			button ifNotNil: [ self addMorphBack: button ] ]
]

{ #category : 'taskbar' }
TaskbarMorph >> updateTasks [
	"Check for changes in the world's submorphs.
	Note that if the task attributes change then a
	task will be considered dead along with a new replacement."

	| wm deadTasks newTasks taskbarTasksFromWorldMorph |
	wm := self windows.
	taskbarTasksFromWorldMorph := (wm collect: [ :m | m taskbarTask ])
		                              reject: [ :task | task isNil ].

	self tasks: taskbarTasksFromWorldMorph.
	deadTasks := self orderedTasks difference: self tasks.
	newTasks := self tasks difference: self orderedTasks.
	(newTasks isEmpty and: [ deadTasks isEmpty ]) ifTrue: [ ^ self ]. "no changes"
	newTasks copy do: [ :t |
		self orderedTasks
			detect: [ :ot | ot morph = t morph ]
			ifFound: [ :ot |
				self orderedTasks replaceAll: ot with: t.
				deadTasks remove: ot.
				newTasks remove: t ] ]. "replace in order any changed tasks."
	self orderedTasks
		removeAll: deadTasks;
		addAll: newTasks reversed.
	self updateTaskButtons.
	self defer: [ "may have a different number of rows"
		self layoutChanged ]
]

{ #category : 'accessing' }
TaskbarMorph >> wantsToBeTopmost [
	"Answer if the receiver want to be one of the topmost
	objects in its owner."

	^ true
]

{ #category : 'taskbar' }
TaskbarMorph >> windows [

	^ (self worldMorphs reject: [ :morph | morph hasProperty: #isClosed ]) asOrderedCollection
]

{ #category : 'taskbar' }
TaskbarMorph >> worldMorphs [
	"Answer the world's submorphs plus those in hand.
	Nasty case since hand removes the morph before dropping"

	^self world submorphs,
		((self tasks
			select: [:t | t morph owner = self world activeHand])
				collect: [:t | t morph])
]
