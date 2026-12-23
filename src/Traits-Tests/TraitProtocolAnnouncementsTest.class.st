"
I test the protocol announcements of a class that uses a trait.
"
Class {
	#name : 'TraitProtocolAnnouncementsTest',
	#superclass : 'AbstractClassDescriptionAnnouncementTest',
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'tests' }
TraitProtocolAnnouncementsTest >> testAddProtocolAnnouncedOnlyInTrait [

	| trait |
	[
		trait := self class classInstaller make: [ :aBuilder |
				         aBuilder
					         beTrait;
					         name: 'TraitForTest';
					         package: self packageNameForTests , '2' ].

		self testedClass: (self testedClass classInstaller update: self testedClass to: [ :aBuilder | aBuilder traits: trait ]).

		self when: ProtocolAdded do: [ :ann |
				self assert: ann protocol name equals: #king.
				self assert: ann classReorganized name equals: 'TraitForTest' ].

		trait addProtocol: #king.
		self assert: self numberOfAnnouncements equals: 1 ] ensure: [
		self packageOrganizer removePackage: self packageNameForTests , '2' ]
]
