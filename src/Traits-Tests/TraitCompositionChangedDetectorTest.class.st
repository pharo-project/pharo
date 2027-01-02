"
I am a class to tests the trait composition detector of the shift class builder. 

I ensure that I detect a change if we update a trait composition and that I do not find any change if the trait composition stay the same
"
Class {
	#name : 'TraitCompositionChangedDetectorTest',
	#superclass : 'TraitAbstractTest',
	#instVars : [
		'newBuilder',
		'usedTrait'
	],
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'running' }
TraitCompositionChangedDetectorTest >> setUp [

	super setUp.
	usedTrait := self newTrait: #TShTestForClass with: #( tivar1 ) traits: {  }.
	newBuilder := ShiftClassBuilder new
		              fillFor: usedTrait;
		              yourself
]

{ #category : 'tests' }
TraitCompositionChangedDetectorTest >> testChangeInTraitCompositionIsDetected [

	| newTrait |
	[
		newTrait := self class classInstaller make: [ :builder |
				            builder
					            beTrait;
					            name: #TToUseForChangeComparison;
					            package: self packageNameForTests ].
		newBuilder traits: newTrait.

		self denyEmpty: (TraitCompositionChangedDetector builder: newBuilder) compareClass.
		self shouldnt: [ newBuilder compareWithOldClass ] raise: ShNoChangesInClass ] ensure: [ newTrait ifNotNil: [ newTrait removeFromSystem ] ]
]

{ #category : 'tests' }
TraitCompositionChangedDetectorTest >> testNoChangeInTraitCompositionIsDetected [

	newBuilder traits: {  }.

	self assertEmpty: (TraitCompositionChangedDetector builder: newBuilder) compareClass.
	self should: [ newBuilder compareWithOldClass ] raise: ShNoChangesInClass
]
