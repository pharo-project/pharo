Extension { #name : 'ClyCommandGroupMenuRenderer' }

{ #category : '*Calypso-Browser' }
ClyCommandGroupMenuRenderer >> notebookActionsFor: aPresentedCommand [
	"The notebook action buttons of one command, nothing when it cannot run."
	| activator |
	aPresentedCommand isActive ifFalse: [ ^ #() ].
	activator := aPresentedCommand activator.
	^ { ClyNotebookPageActionButtonMorph forAction: (ClyNotebookPageAction
		action: [ activator executeCommand ]
		icon: aPresentedCommand command browserTabActionIcon
		label: activator commandDescription) }
]

{ #category : '*Calypso-Browser' }
ClyCommandGroupMenuRenderer >> notebookActionsOf: aPresentedRoot [
	"Answers the notebook actions of the tab tree, sorted flat over all groups."
	| sorted |
	sorted := (aPresentedRoot entries flatCollect: [ :group | group entries ]) asSortedCollection: [ :a :c |
		a order = c order ifTrue: [ a dynamicName <= c dynamicName ] ifFalse: [ a order <= c order ] ].
	^ sorted flatCollect: [ :each | self notebookActionsFor: each ]
]

{ #category : '*Calypso-Browser' }
ClyCommandGroupMenuRenderer >> renderToolbarItem: aPresentedCommand on: aToolbarMorph [
	"Adds the toolbar item of one active command: its widget, or a button for its activator, decorated with its balloon and icon when it asks for it."
	| activator command item |
	aPresentedCommand isActive ifFalse: [ ^ self ].
	activator := aPresentedCommand activator.
	command := aPresentedCommand command.
	item := (command toolbarItemFor: activator) ifNil: [ ClyBrowserButtonMorph activatingBy: activator ].
	command decoratesToolbarItem ifTrue: [
		command description ifNotNil: [ :text | item setBalloonText: text ].
		command defaultMenuIconFormSet ifNotNil: [ :iconFormSet | item addIcon: iconFormSet asMorph ] ].
	aToolbarMorph addNewItem: item
]

{ #category : '*Calypso-Browser' }
ClyCommandGroupMenuRenderer >> renderToolbarOf: aPresentedRoot on: aToolbarMorph [
	"Draws the toolbar tree: a separator before each group that has an active entry, then each entry in order."
	aPresentedRoot entries do: [ :group |
		(group entries anySatisfy: [ :each | each isActive ]) ifTrue: [
			aToolbarMorph submorphs ifNotEmpty: [ aToolbarMorph addNewItem: ClyToolbarSeparatorMorph new ].
			group entries do: [ :each | self renderToolbarItem: each on: aToolbarMorph ] ] ]
]
