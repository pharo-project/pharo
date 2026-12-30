"
I'm the background style of a VTermOutputDriver
I'm characterized by the color of the background that will be printed.
"
Class {
	#name : 'VTermOutputBackground',
	#superclass : 'VTermOutputStyleElement',
	#pools : [
		'VTermOutputStyles'
	],
	#category : 'System-CommandLine-TextSupport',
	#package : 'System-CommandLine-TextSupport'
}

{ #category : 'comparing' }
VTermOutputBackground >> = aBackground [
	self == aBackground ifTrue: [ ^ true ].
	self species = aBackground species ifFalse: [ ^ false ].
	^ self color = aBackground color
]

{ #category : 'comparing' }
VTermOutputBackground >> hash [
	^ self species hash bitXor: self color hash
]
