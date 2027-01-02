"
I represent instance variable of class.
I am like slot but include explicit information about defining class.

You can create my instance using:
	ClyInstanceVariable named: #x definedIn: Point.
	ClyInstanceVariable on: aSlot definedIn: aClass
"
Class {
	#name : 'ClyInstanceVariable',
	#superclass : 'ClyVariable',
	#category : 'Calypso-SystemQueries-Domain',
	#package : 'Calypso-SystemQueries',
	#tag : 'Domain'
}

{ #category : 'instance creation' }
ClyInstanceVariable class >> named: aSymbol definedIn: aClass [
	^self
		on: (aClass slotNamed: aSymbol)
		definedIn: aClass
]

{ #category : 'queries' }
ClyInstanceVariable class >> queryClass [
	^ClyAllInstanceVariablesQuery
]

{ #category : 'testing' }
ClyInstanceVariable >> actualVariableIn: aMethod [
	"Each user of a trait has its own copy of the slots of the trait: the methods of a user access its copy."

	self isDefinedInTrait ifFalse: [ ^ actualVariable ].
	^ (self slotVisibleFrom: aMethod methodClass) ifNil: [ actualVariable ]
]

{ #category : 'accessing' }
ClyInstanceVariable >> detectDefiningClassFrom: anUserClass [

	(anUserClass slots includes: actualVariable) ifTrue: [
		definingClass := anUserClass.
		^self].

	anUserClass isRootInEnvironment ifTrue: [
		self error: 'Cant find the class defining variable' ].

	self detectDefiningClassFrom: anUserClass superclass
]

{ #category : 'testing' }
ClyInstanceVariable >> isAccessibleFrom: aClass [

	(aClass = definingClass or: [ aClass inheritsFrom: definingClass ]) ifTrue: [ ^ true ].
	^ self isDefinedInTrait and: [ (self slotVisibleFrom: aClass) isNotNil ]
]

{ #category : 'testing' }
ClyInstanceVariable >> isClassVariable [
	^false
]

{ #category : 'testing' }
ClyInstanceVariable >> isDefinedInTrait [

	^ definingClass instanceSide isTrait
]

{ #category : 'testing' }
ClyInstanceVariable >> isLive [

	^definingClass isClassSide
]

{ #category : 'accessing' }
ClyInstanceVariable >> liveObject [
	"Answer the class holding my value when I am a class side variable. A variable coming from a trait has a value in each user of the trait."

	^ (self isDefinedInTrait
		   ifTrue: [ actualVariable owningClass ]
		   ifFalse: [ definingClass ]) instanceSide
]

{ #category : 'operations' }
ClyInstanceVariable >> openValueInspector [

	definingClass isClassSide ifTrue: [ ^ (actualVariable read: self liveObject) inspect ].

	super openInspector
]

{ #category : 'private' }
ClyInstanceVariable >> slotVisibleFrom: aClass [
	"Answer the slot of aClass, its own or an inherited one, which comes from my definition, or nil."

	^ aClass allSlots detect: [ :each | each name = self name and: [ each definingClass = definingClass ] ] ifNone: [ nil ]
]
