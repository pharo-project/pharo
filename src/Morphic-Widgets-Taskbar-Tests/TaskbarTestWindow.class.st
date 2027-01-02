"
I am a window that always answers the same icon.
In an image without icons, each request of an icon answers a new empty form. The tasks of a window are then never equal, and the taskbar replaces its buttons at each update.
"
Class {
	#name : 'TaskbarTestWindow',
	#superclass : 'SystemWindow',
	#instVars : [
		'testIcon'
	],
	#category : 'Morphic-Widgets-Taskbar-Tests-DragAndDrop',
	#package : 'Morphic-Widgets-Taskbar-Tests',
	#tag : 'DragAndDrop'
}

{ #category : 'accessing' }
TaskbarTestWindow >> iconNamed: aSymbol [

	^ testIcon ifNil: [ testIcon := Form extent: 16 @ 16 ]
]
