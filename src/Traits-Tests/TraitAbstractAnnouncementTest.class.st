"
I am the superclass of the tests that count the announcements made when a trait used by a class changes
"
Class {
	#name : 'TraitAbstractAnnouncementTest',
	#superclass : 'TraitAbstractTest',
	#instVars : [
		'class',
		'numberOfAnnouncements'
	],
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'testing' }
TraitAbstractAnnouncementTest class >> isAbstract [

	^ self == TraitAbstractAnnouncementTest
]

{ #category : 'running' }
TraitAbstractAnnouncementTest >> setUp [

	super setUp.
	numberOfAnnouncements := 0.
	class := self newClass: #TraitAnnouncementGeneratedTestClass
]

{ #category : 'running' }
TraitAbstractAnnouncementTest >> tearDown [

	self class codeChangeAnnouncer unsubscribe: self.
	super tearDown
]

{ #category : 'utilities' }
TraitAbstractAnnouncementTest >> when: anAnnouncement do: aBlock [

	self class codeChangeAnnouncer
		when: anAnnouncement
		do: [ :ann |
			numberOfAnnouncements := numberOfAnnouncements + 1.
			aBlock cull: ann ]
		for: self
]
