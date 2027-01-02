"
A TaskbarMorphTest is a test class for testing the behavior of TaskbarMorph
"
Class {
	#name : 'TaskbarMorphTest',
	#superclass : 'TaskMorphTest',
	#instVars : [
		'taskbar',
		'world'
	],
	#category : 'Morphic-Widgets-Taskbar-Tests',
	#package : 'Morphic-Widgets-Taskbar-Tests'
}

{ #category : 'mocking taskbar' }
TaskbarMorphTest >> addTaskWithWindow [

	| newTask morph |
	morph := SystemWindow new.
	newTask := self newTaskFor: morph.
"	self orderedTasks add: newTask."
	^ newTask
]

{ #category : 'mocking world' }
TaskbarMorphTest >> addWindow [
	^world addWindowToWorld
]

{ #category : 'mocking world' }
TaskbarMorphTest >> addWindowToWorld [
	| morph |
	morph := Morph new.
	windows add: morph.
	^morph
]

{ #category : 'mocking taskbar' }
TaskbarMorphTest >> orderedTasks [
	^tasks
]

{ #category : 'mocking taskbar' }
TaskbarMorphTest >> orderedTasks: aCollection [
	tasks:= aCollection
]

{ #category : 'mocking world' }
TaskbarMorphTest >> putOnTop: aMorph [
	windows remove: aMorph.
	windows addLast: aMorph
]

{ #category : 'mocking world' }
TaskbarMorphTest >> removeWindow: aMorph [
	windows remove: aMorph
]

{ #category : 'mocking taskbar' }
TaskbarMorphTest >> tasks [
	^tasks
]

{ #category : 'tests' }
TaskbarMorphTest >> testCanBeMovedLeftIfItsNotTheFirstTask [

	| firstTask secondTask taskbarMorph |

	taskbar := self.
	world := self.
	taskbar updateTasks.
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	secondTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask . secondTask } asOrderedCollection.

	self assert: (taskbarMorph canMoveLeft: secondTask morph)
]

{ #category : 'tests' }
TaskbarMorphTest >> testCanBeMovedRightIfItsNotTheLastTask [

	| firstTask secondTask taskbarMorph |

	taskbar := self.
	world := self.
	taskbar updateTasks.

	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	secondTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask . secondTask } asOrderedCollection.

	self assert: (taskbarMorph canMoveRight: firstTask morph)
]

{ #category : 'tests' }
TaskbarMorphTest >> testCantBeMovedLeftIfItsTheFirstTask [

	| firstTask secondTask taskbarMorph |

	taskbar := self.
	world := self.
	taskbar updateTasks.
	
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	secondTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask . secondTask } asOrderedCollection.

	self deny: (taskbarMorph canMoveLeft: firstTask morph)
]

{ #category : 'tests' }
TaskbarMorphTest >> testCantBeMovedRightIfItsTheLastTask [

	| firstTask secondTask taskbarMorph |
	
	taskbar := self.
	world := self.
	taskbar updateTasks.
	
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	secondTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask . secondTask } asOrderedCollection.

	self deny: (taskbarMorph canMoveRight: secondTask morph)
]

{ #category : 'tests' }
TaskbarMorphTest >> testEmptyTaskBarList [

	taskbar := self.
	world := self.
	taskbar updateTasks.

	self assert: taskbar tasks size equals: 0
]

{ #category : 'tests' }
TaskbarMorphTest >> testIfTheTestedMethodIstheSameThatTheOneUsedInProd [

	self assert: self theMethodInProdThatShouldBeTested bytecodes equals: (self class >> #updateOrderedTasksFrom:) bytecodes
]

{ #category : 'tests - drag and drop' }
TaskbarMorphTest >> testMoveNonExistentTaskIsNoOp [
	| taskbarMorph task1 task2 unknownTask |
	taskbarMorph := TaskbarMorph new.
	task1 := self newTaskWithLabel: 'Task 1'.
	task2 := self newTaskWithLabel: 'Task 2'.
	unknownTask := self newTaskWithLabel: 'Unknown'.
	taskbarMorph orderedTasks: { task1. task2 } asOrderedCollection.
	taskbarMorph moveTask: unknownTask toIndex: 1.

	self assert: taskbarMorph orderedTasks first equals: task1.
	self assert: taskbarMorph orderedTasks second equals: task2
]

{ #category : 'tests - drag and drop' }
TaskbarMorphTest >> testMoveTaskToIndexChangesOrder [
	| taskbarMorph task1 task2 task3 |
	taskbarMorph := TaskbarMorph new.
	task1 := self newTaskWithLabel: 'Task 1'.
	task2 := self newTaskWithLabel: 'Task 2'.
	task3 := self newTaskWithLabel: 'Task 3'.
	taskbarMorph orderedTasks: { task1. task2. task3 } asOrderedCollection.
	taskbarMorph moveTask: task3 toIndex: 1.

	self assert: taskbarMorph orderedTasks first equals: task3.
	self assert: taskbarMorph orderedTasks second equals: task1.
	self assert: taskbarMorph orderedTasks third equals: task2
]

{ #category : 'tests - drag and drop' }
TaskbarMorphTest >> testMoveTaskToOutOfBoundsIndexClamps [
	| taskbarMorph task1 task2 |
	taskbarMorph := TaskbarMorph new.
	task1 := self newTaskWithLabel: 'Task 1'.
	task2 := self newTaskWithLabel: 'Task 2'.
	taskbarMorph orderedTasks: { task1. task2 } asOrderedCollection.
	taskbarMorph moveTask: task1 toIndex: 999.

	self assert: taskbarMorph orderedTasks last equals: task1
]

{ #category : 'tests - drag and drop' }
TaskbarMorphTest >> testMoveTaskToSameIndexIsNoOp [
	| taskbarMorph task1 task2 |
	taskbarMorph := TaskbarMorph new.
	task1 := self newTaskWithLabel: 'Task 1'.
	task2 := self newTaskWithLabel: 'Task 2'.
	taskbarMorph orderedTasks: { task1. task2 } asOrderedCollection.
	taskbarMorph moveTask: task1 toIndex: 1.

	self assert: taskbarMorph orderedTasks first equals: task1.
	self assert: taskbarMorph orderedTasks second equals: task2
]

{ #category : 'tests' }
TaskbarMorphTest >> testMoveTaskbarTaskLeftDoesNothingOnFirstTask [
	| firstTask taskbarMorph |
	taskbar := self.
	world := self.
	taskbar updateTasks.
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask } asOrderedCollection.
	taskbarMorph move: firstTask withOffset: -1.

	self assert: firstTask equals: taskbarMorph orderedTasks first
]

{ #category : 'tests' }
TaskbarMorphTest >> testMoveTaskbarTaskLeftMovesItOnePositionToTheLeft [
	| firstTask secondTask taskbarMorph |
	taskbar := self.
	world := self.
	taskbar updateTasks.
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	secondTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask. secondTask } asOrderedCollection.
	taskbarMorph move: secondTask withOffset: -1.

	self assert: secondTask equals: taskbarMorph orderedTasks first
]

{ #category : 'tests' }
TaskbarMorphTest >> testMoveTaskbarTaskRightDoesNothingOnLastTask [
	| firstTask taskbarMorph |
	taskbar := self.
	world := self.
	taskbar updateTasks.
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask } asOrderedCollection.
	taskbarMorph move: firstTask withOffset: 1.

	self assert: firstTask equals: taskbarMorph orderedTasks first
]

{ #category : 'tests' }
TaskbarMorphTest >> testMoveTaskbarTaskRightMovesItOnePositionToTheRight [
	| firstTask secondTask taskbarMorph |
	taskbar := self.
	world := self.
	taskbar updateTasks.
	taskbarMorph := TaskbarMorph new.
	firstTask := self addTaskWithWindow.
	secondTask := self addTaskWithWindow.
	taskbarMorph orderedTasks: { firstTask. secondTask } asOrderedCollection.
	taskbarMorph move: firstTask withOffset: 1.

	self assert: firstTask equals: taskbarMorph orderedTasks last
]

{ #category : 'tests' }
TaskbarMorphTest >> testTaskButtonsReachWorldEdge [

	| taskbarMorph button |
	taskbarMorph := TaskbarMorph new.
	button := Morph new extent: 80 @ 20; yourself.
	taskbarMorph addMorphBack: button.
	taskbarMorph fullBounds.

	self assert: taskbarMorph layoutInset bottom equals: 0.
	self assert: taskbarMorph layoutInset left equals: 0.
	self assert: button bounds bottom equals: taskbarMorph bounds bottom.
	self assert: button bounds left equals: taskbarMorph bounds left
]

{ #category : 'tests' }
TaskbarMorphTest >> testUpdateEmptyTaskBarWithNewWindow [
	taskbar := self.
	world := self.
	world addWindow.
	taskbar updateTasks.
	self assert: taskbar tasks size equals: 1
]

{ #category : 'tests' }
TaskbarMorphTest >> testUpdateTaskBarShouldContainsTaskbarTasks [
	taskbar := self.
	world := self.
	world addWindow.
	taskbar updateTasks.
	self assert: (taskbar tasks first isKindOf: TaskbarTask)
]

{ #category : 'tests' }
TaskbarMorphTest >> testUpdateTaskBarShouldContainsTaskbarTasksForEachWindow [
	| window1 window2 |
	taskbar := self.
	world := self.
	window1 := world addWindow.
	window2 := world addWindow.
	taskbar updateTasks.
	self assert: taskbar tasks first morph equals: window1.
	self assert: taskbar tasks second morph equals: window2
]

{ #category : 'tests' }
TaskbarMorphTest >> testWhenChangingOrderInWorldListTaskOrderShouldRemains [
	| window1 window2 |
	taskbar := self.
	world := self.
	window1 := world addWindow.
	window2 := world addWindow.
	taskbar updateTasks.
	world putOnTop: window1.
	taskbar updateTasks.
	self assert: taskbar tasks first morph equals: window1.
	self assert: taskbar tasks second morph equals: window2
]

{ #category : 'tests' }
TaskbarMorphTest >> testWhenRemovingWindowInWorldListTaskListShouldUpdateConsequently [
	| window1 window2 |
	taskbar := self.
	world := self.
	window1 := world addWindow.
	window2 := world addWindow.
	taskbar updateTasks.
	world removeWindow: window1.
	taskbar updateTasks.
	self assert: taskbar tasks size equals: 1.
	self assert: taskbar tasks first morph equals: window2
]

{ #category : 'the real thing - aka: the test subject' }
TaskbarMorphTest >> theMethodInProdThatShouldBeTested [
	^ TaskbarMorph >> #updateOrderedTasksFrom:
]

{ #category : 'the real thing - aka: the test subject' }
TaskbarMorphTest >> updateOrderedTasksFrom: tasksThatShouldBeUpdated [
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

{ #category : 'mocking taskbar' }
TaskbarMorphTest >> updateTasks [
	| tasksThatShouldBeUpdated  |
	tasksThatShouldBeUpdated := windows
		collect: [ :window | self newTaskFor: window ].
	self updateOrderedTasksFrom: tasksThatShouldBeUpdated
]
