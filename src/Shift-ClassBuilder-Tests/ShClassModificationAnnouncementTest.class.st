"
I check what a modification of a hierarchy announces: each class and metaclass that it changes, once, a superclass before its subclasses.
"
Class {
	#name : 'ShClassModificationAnnouncementTest',
	#superclass : 'ShClassModificationTest',
	#category : 'Shift-ClassBuilder-Tests-Installer',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Installer'
}

{ #category : 'helpers' }
ShClassModificationAnnouncementTest >> namesOfTheClassesAnnouncedWhile: aBlock [
	"Answer, in order, the name of each class or metaclass whose modification is announced"

	| names |
	names := OrderedCollection new.
	self class codeChangeAnnouncer when: ClassModificationApplied do: [ :announcement | names add: announcement classAffected name ] for: self.
	aBlock value.
	^ names
]

{ #category : 'tests' }
ShClassModificationAnnouncementTest >> testAddingAClassSideSlotAnnouncesEachMetaclassOnce [
	"The metaclasses of the subclasses inherit the new slot"

	| names |
	self buildHierarchy.

	names := self namesOfTheClassesAnnouncedWhile: [ self redefine: root with: [ :builder | builder classSlots: #( counter ) ] ].

	self assert: names size equals: 3.
	self assertCollection: names hasSameElements: (self hierarchyClasses collect: [ :class | class class name ])
]

{ #category : 'tests' }
ShClassModificationAnnouncementTest >> testAddingAClassVariableAnnouncesTheSubclasses [
	"Their methods see the new class variable: they are rebuilt"

	| names |
	self buildHierarchy.

	names := self namesOfTheClassesAnnouncedWhile: [ self redefine: root with: [ :builder | builder sharedVariables: #( Shared ) ] ].

	self assert: names first equals: root name.
	self assertCollection: names hasSameElements: (self hierarchyClasses collect: [ :class | class name ])
]
