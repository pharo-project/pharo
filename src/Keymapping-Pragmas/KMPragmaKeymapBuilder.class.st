"
I am a singleton object, subscribed to system events, to listen to the creation of methods marked with the <keymap> and keymap:> pragmas.

When I listen one of those events, I reinitialize the KMRepository default instance and reload it with all declared keymaps.
"
Class {
	#name : 'KMPragmaKeymapBuilder',
	#superclass : 'Object',
	#instVars : [
		'model',
		'registeredKeymaps'
	],
	#classVars : [
		'UniqueInstace'
	],
	#category : 'Keymapping-Pragmas',
	#package : 'Keymapping-Pragmas'
}

{ #category : 'class initialization' }
KMPragmaKeymapBuilder class >> initialize [

	self uniqueInstance reset.
	self registerInterestToSystemAnnouncement
]

{ #category : 'private' }
KMPragmaKeymapBuilder class >> methodAnnouncementReceived: anAnnouncement [

	| method |
	method := anAnnouncement methodAffected.
	method ifNil: [ ^ self ].
	method hasPragma ifFalse: [ ^ self ].
	(method pragmas anySatisfy: [ :pragma | self pragmas includes: pragma selector ])
		ifTrue: [
			method isInstalled ifTrue: [ method cachePragmas ].
			self uniqueInstance reset ]
]

{ #category : 'instance creation' }
KMPragmaKeymapBuilder class >> pragmas [
	^#(#keymap #keymap:)
]

{ #category : 'system-events' }
KMPragmaKeymapBuilder class >> registerInterestToSystemAnnouncement [

	self release.
	self codeChangeAnnouncer weak when: MethodAdded , MethodModified , MethodRemoved send: #methodAnnouncementReceived: to: self
]

{ #category : 'instance creation' }
KMPragmaKeymapBuilder class >> release [

	self codeChangeAnnouncer unsubscribe: self
]

{ #category : 'instance creation' }
KMPragmaKeymapBuilder class >> uniqueInstance [
	^UniqueInstace ifNil: [ UniqueInstace := self new ]
]

{ #category : 'accessing' }
KMPragmaKeymapBuilder >> builder [
	^ self
]

{ #category : 'registrations handling' }
KMPragmaKeymapBuilder >> collectRegistrations [

	| menu |
	menu := PragmaMenuAndShortcutRegistration model: self.
	self pragmas
		do: [ :prg |
			prg methodClass instanceSide
				perform: prg methodSelector
				with:
					(menu
						platform: prg arguments;
						yourself) ].
	^ self interpretRegistration: menu
]

{ #category : 'private' }
KMPragmaKeymapBuilder >> interpretRegistration: aRegistration [

	| collected |
	collected := Set new.
	aRegistration handOutItems do: [ :item |
		| node |
		node := KMKeymapBuilder
					for: item shortcut
					platform: item platform.
		item help
			ifNil: [
				node
					category: item category
					shortcut: item default
					do: item action ]
			ifNotNil: [
				node
					category: item category
					shortcut: item default
					do: item action
					description: item help ].
		item default combinationsDo: [ :combination |
			collected add: { item category. item shortcut. combination platform } ] ].
	self registeredKeymaps addAll: collected.
	^ collected
]

{ #category : 'accessing' }
KMPragmaKeymapBuilder >> itemReceiver [
	^ model
]

{ #category : 'accessing' }
KMPragmaKeymapBuilder >> model [
	^ model
]

{ #category : 'accessing' }
KMPragmaKeymapBuilder >> model: anObject [
	model := anObject
]

{ #category : 'accessing' }
KMPragmaKeymapBuilder >> pragmaKeywords [
	"Returns the pragmas keyword used to select pragmas"
	^  self class pragmas
]

{ #category : 'registrations handling' }
KMPragmaKeymapBuilder >> pragmas [

	"Return all pragmas which keyword is self pragmaKeyword"

	^ (self pragmaKeywords flatCollect: [ :each | Pragma allNamed: each ])
		  select: [ :prg | prg methodSelector numArgs = 1 ]
]

{ #category : 'accessing' }
KMPragmaKeymapBuilder >> registeredKeymaps [

	^ registeredKeymaps ifNil: [ registeredKeymaps := Set new ]
]

{ #category : 'dependencies' }
KMPragmaKeymapBuilder >> release [

	model := nil.
	registeredKeymaps := nil
]

{ #category : 'private' }
KMPragmaKeymapBuilder >> removeStaleKeymaps: staleKeymaps [

	staleKeymaps do: [ :entry |
		| categoryName shortcutName platform |
		categoryName := entry first.
		shortcutName := entry second.
		platform := entry third.
		(KMRepository default includesCategoryNamed: categoryName) ifTrue: [
			(KMRepository default categoryForName: categoryName)
				removeKeymapNamed: shortcutName
				at: platform ] ]
]

{ #category : 'initialization' }
KMPragmaKeymapBuilder >> reset [

	| previousKeymaps newKeymaps |
	previousKeymaps := self registeredKeymaps copy.
	newKeymaps := self collectRegistrations.
	self removeStaleKeymaps: (previousKeymaps difference: newKeymaps).
	registeredKeymaps := newKeymaps
]
