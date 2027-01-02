"
I check who hears that a window closes: the window itself, and the world it was in. Each test has a new world, so I need no UI.
"
Class {
	#name : 'SystemWindowCloseTest',
	#superclass : 'TestCase',
	#instVars : [
		'world'
	],
	#category : 'Morphic-Desktop-Tests',
	#package : 'Morphic-Desktop-Tests'
}

{ #category : 'helpers' }
SystemWindowCloseTest >> does: anAnnouncer hearThatCloses: aWindow [
	"Delete aWindow, and answer whether anAnnouncer hears about it.
	All the worlds share one announcer, so look only at aWindow, and unsubscribe at the end"

	| heard |
	heard := false.
	anAnnouncer
		when: WindowClosed
		do: [ :announcement | announcement window == aWindow ifTrue: [ heard := true ] ]
		for: self.
	[ aWindow delete ] ensure: [ anAnnouncer unsubscribe: self ].
	^ heard
]

{ #category : 'running' }
SystemWindowCloseTest >> setUp [

	super setUp.
	world := WorldMorph new
]

{ #category : 'tests' }
SystemWindowCloseTest >> testClosingAWindowTellsItsWorld [

	| window |
	window := SystemWindow new.
	world addMorph: window.

	self assert: (self does: world announcer hearThatCloses: window)
]

{ #category : 'tests' }
SystemWindowCloseTest >> testClosingAWindowThatWasNeverShown [
	"It has no world to tell. This must not fail, also when there is no current world"

	| window |
	window := SystemWindow new.

	self assert: (self does: window announcer hearThatCloses: window).

	window := SystemWindow new.
	self deny: (self does: world announcer hearThatCloses: window)
]
