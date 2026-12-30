"
I'm the style of a VTermOutputDriver.
I have a font, a background and a styles and I'm able to modify them to change the color of font (for example) or to add styles
I can't delete my styles, to get a basic VTermOutputStyle you must create a new one.
"
Class {
	#name : 'VTermOutputStyle',
	#superclass : 'Object',
	#instVars : [
		'font',
		'background',
		'styles'
	],
	#category : 'System-CommandLine-TextSupport',
	#package : 'System-CommandLine-TextSupport'
}

{ #category : 'comparing' }
VTermOutputStyle >> = aStyle [
	self == aStyle ifTrue: [ ^ true ].
	self species = aStyle species ifFalse: [ ^ false ].
	^ (self font = aStyle font and: [ self background = aStyle background ])
		and: [ self styles = aStyle styles ]
]

{ #category : 'styling' }
VTermOutputStyle >> addStyle: aString [
	self styles add:aString
]

{ #category : 'accessing' }
VTermOutputStyle >> background [
	^ background
]

{ #category : 'accessing' }
VTermOutputStyle >> font [

	^ font
]

{ #category : 'comparing' }
VTermOutputStyle >> hash [
	^ ((self species hash bitXor: self font hash) bitXor: self background hash)
		bitXor: self styles hash
]

{ #category : 'initialization' }
VTermOutputStyle >> initialize [

	super initialize.
	styles := Set new.
	font := VTermOutputFont new.
	background := VTermOutputBackground new
]

{ #category : 'copying' }
VTermOutputStyle >> postCopy [
	font := self font copy.
	background := self background copy.
	styles :=  self styles copy
]

{ #category : 'styling' }
VTermOutputStyle >> styles [
	^styles
]
