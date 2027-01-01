"
Description
--------------------

I am a Morph of the form of a Menubar that can be displayed at the top of the World. 

You can disable me with: `self showMenubar: false`.

For now, when you open me, by default I will use the world menu pragma to collect the items to display. If you want a custom menu, just update the WorldMenu pragma to use.
When a method with this pragma changes, I am replaced at the next cycle of the world.
 
Internal Representation and Key Implementation Points.
--------------------

    Instance Variables
	menuBarItems:		<aCollection>	A collection of items to show at the root of the Menubar. Those items can also contains submenus.

"
Class {
	#name : 'MenubarMorph',
	#superclass : 'DockingBarMorph',
	#instVars : [
		'menuBarItems'
	],
	#classVars : [
		'ShowMenubar',
		'WorldToReset'
	],
	#category : 'Morphic-Widgets-Menubar-View',
	#package : 'Morphic-Widgets-Menubar',
	#tag : 'View'
}

{ #category : 'instance creation' }
MenubarMorph class >> closeAll [

	self currentWorld submorphs
		select: [ :e | e isKindOf: MenubarMorph ]
		thenDo: [ :e | e delete ]
]

{ #category : 'class initialization' }
MenubarMorph class >> initialize [
	"Opening the menubar in the world is part of starting Morphic (see MorphicInitialization)"

	ShowMenubar := true.
	self install
]

{ #category : 'instance creation' }
MenubarMorph class >> install [
	"Unsubscribe to subscribe only once"

	self codeChangeAnnouncer unsubscribe: self.
	self codeChangeAnnouncer weak when: MethodAnnouncement send: #methodAnnouncementReceived: to: self
]

{ #category : 'settings' }
MenubarMorph class >> menubarSettingOn: aBuilder [

	<systemsettings>
	(aBuilder setting: #showMenubar)
		target: self;
		parentName: #morphic;
		label: 'Show menubar';
		defaultValue: true;
		description: 'Whether the world''s menubar should be shown or not.'
]

{ #category : 'instance creation' }
MenubarMorph class >> methodAnnouncementReceived: anAnnouncement [

	(anAnnouncement methodAffected hasPragmaNamed: #worldMenu)
		ifTrue: [ self requestReset ]
]

{ #category : 'instance creation' }
MenubarMorph class >> open [
	<script>

	self openIn: self currentWorld
]

{ #category : 'instance creation' }
MenubarMorph class >> openIn: aWorld [
	"Open a menubar at the top of aWorld, with the items of its world menu"

	self showMenubar ifFalse: [ ^ self ].

	self new
		menuBarItems: aWorld worldState menuBuilder menuSpec items;
		openIn: aWorld
]

{ #category : 'class initialization' }
MenubarMorph class >> requestReset [
	"Reset the menubar at the next cycle of the world, only once for all the requests received before it. Loading a package can add many methods to the world menu and this avoid to reset multiple times."

	| world |
	world := self currentWorld ifNil: [ ^ self ].
	WorldToReset == world ifTrue: [ ^ self ].
	WorldToReset := world.
	world defer: [
		WorldToReset := nil.
		self reset ]
]

{ #category : 'class initialization' }
MenubarMorph class >> reset [
	"Reopen the menubar, to show a changed world menu. Before Morphic's initialization installs a world there is no menubar to reset"

	<script>
	self currentWorld ifNil: [ ^ self ].
	self closeAll.
	self open
]

{ #category : 'accessing' }
MenubarMorph class >> showMenubar [
	^ ShowMenubar
]

{ #category : 'accessing' }
MenubarMorph class >> showMenubar: aBoolean [
	ShowMenubar := aBoolean.
	self reset
]

{ #category : 'construction' }
MenubarMorph >> addSeparator [
	self addMorphBack: MenubarSeparatorMorph new
]

{ #category : 'initialization' }
MenubarMorph >> defaultBorderWidth [
	^ self theme menubarBorderWidthFor: self
]

{ #category : 'accessing - defaults' }
MenubarMorph >> defaultColor [
	^ self theme menubarFillStyleFor: self
]

{ #category : 'adding' }
MenubarMorph >> drawSubmenuMarkerOn: aCanvas [

	"Nothing"
]

{ #category : 'initialization' }
MenubarMorph >> initialize [
	super initialize.
	self cellInset: 7
]

{ #category : 'testing' }
MenubarMorph >> isMenubar [
	^ true
]

{ #category : 'accessing' }
MenubarMorph >> menuBarItems [
	^ menuBarItems
]

{ #category : 'accessing' }
MenubarMorph >> menuBarItems: anObject [
	menuBarItems := anObject
]

{ #category : 'construction' }
MenubarMorph >> newMenuItem [

	^ MenubarItemMorph new
]

{ #category : 'accessing' }
MenubarMorph >> open [

	self openIn: self currentWorld
]

{ #category : 'accessing' }
MenubarMorph >> openIn: aWorld [
	self menuBarItems
		do: [ :each |
			self
				add: each label
				icon: each icon
				help: each help
				subMenu: (each subMenu ifNotNil: #asMenubarMenuMorph)
				action: each action
				keyText: each keyText.
			each separator
				ifTrue: [ self addSeparator ] ].
	self
		adhereToTop;
		openInWorld: aWorld
]

{ #category : 'events - processing' }
MenubarMorph >> rejectsEvent: anEvent [
	(anEvent isMouse and: [ anEvent isMouseDown ]) ifTrue: [ ^ (self submorphs anySatisfy: [ :each | each containsPoint: anEvent cursorPoint ]) not ].

	^ super rejectsEvent: anEvent
]

{ #category : 'accessing' }
MenubarMorph >> repelsMorph: aMorph event: ev [
	^ true
]

{ #category : 'initialization' }
MenubarMorph >> wantsGradientByDefault [
	^ false
]

{ #category : 'accessing' }
MenubarMorph >> wantsYellowButtonMenu [
	"Answer true if the receiver wants a yellow button menu."

	^false
]
