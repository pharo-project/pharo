Extension { #name : 'Class' }

{ #category : '*Shift-ClassBuilder' }
Class >> addClassSlot: aSlot [
	<reflection: 'Class structural modification - Slot modification'>
	^ self classInstaller update: self to: [ :builder |
		builder
			classSlots: (builder classSlots copyWith: aSlot)]
]

{ #category : '*Shift-ClassBuilder' }
Class >> addSlot: aSlot [

	<reflection: 'Class structural modification - Slot modification'>
	^ self classInstaller
		  update: self
		  to: [ :builder | builder slots: (builder slots copyWith: aSlot) ]
]

{ #category : '*Shift-ClassBuilder' }
Class >> removeClassSlot: aSlot [
	<reflection: 'Class structural modification - Slot modification'>
	^ self classInstaller update: self to: [ :builder |
		builder
			classSlots: (builder classSlots reject: [ :slot | slot name = aSlot name ])]
]

{ #category : '*Shift-ClassBuilder' }
Class >> removeSlot: aSlot [
	<reflection: 'Class structural modification - Slot modification'>
	(self localSlots includes: aSlot) ifFalse: [
		self error: aSlot name , ' is not one of my slots' ].

	^ self classInstaller update: self to: [ :builder |
		  builder slots: (builder slots reject: [ :slot | slot name = aSlot name ]) ]
]
