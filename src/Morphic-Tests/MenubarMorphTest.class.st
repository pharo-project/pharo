"
I check when the menubar of a world is replaced after a change of the world menu.
"
Class {
	#name : 'MenubarMorphTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Tests-Widgets',
	#package : 'Morphic-Tests',
	#tag : 'Widgets'
}

{ #category : 'tests' }
MenubarMorphTest >> testChangesOfTheWorldMenuResetTheMenubarOnce [
	"In a world of its own, that the UI process does not cycle"

	| world menubar announcement pendingResets ownerBeforeTheCycle |
	world := WorldMorph new.
	menubar := MenubarMorph new
		           menuBarItems: #(  );
		           yourself.
	announcement := MethodAdded method: WorldState class >> #browseWorldMenuOn:.

	world becomeActiveDuring: [
		menubar openIn: world.
		2 timesRepeat: [ MenubarMorph methodAnnouncementReceived: announcement ].
		pendingResets := world worldState deferredUIMessages size.
		ownerBeforeTheCycle := menubar owner.
		world runStepMethods ].

	self assert: pendingResets equals: 1.
	self assert: ownerBeforeTheCycle identicalTo: world.
	self assert: menubar owner isNil
]
