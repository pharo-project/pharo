"
I'm the font style of a VTermOutputDriver
I'm characterized by the color of the font that will be printed.
"
Class {
	#name : 'VTermOutputFont',
	#superclass : 'VTermOutputStyleElement',
	#category : 'System-CommandLine-TextSupport',
	#package : 'System-CommandLine-TextSupport'
}

{ #category : 'comparing' }
VTermOutputFont >> = aFont [
	self == aFont ifTrue: [ ^ true ].
	self species = aFont species ifFalse: [ ^ false ].
	^ self color = aFont color
]

{ #category : 'comparing' }
VTermOutputFont >> hash [
	^ self species hash bitXor: self color hash
]
