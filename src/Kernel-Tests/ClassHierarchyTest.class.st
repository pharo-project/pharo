"
SUnit tests for the class hierarchy
"
Class {
	#name : 'ClassHierarchyTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Tests-Classes',
	#package : 'Kernel-Tests',
	#tag : 'Classes'
}

{ #category : 'fixing' }
ClassHierarchyTest class >> fixSlotScope [
	"postscript for issue 11596"

	| ivName all candidates toRebuild |
    ivName := 'anIVNameImPrettySureNobodyUses'.
    all := Smalltalk allClasses flatCollect: [ :e | { e . e class } ].
    candidates := all reject: [ :e | e superclass isNil or: [e classLayout slotScope isKindOf: LayoutEmptyScope ] ].
    toRebuild := candidates reject: [ :e | e superclass classLayout slotScope == e classLayout slotScope parentScope ].
    toRebuild sort: [ :a :b | a allSuperclasses size > b allSuperclasses size ].
    toRebuild do: [ :e |
    e addInstVarNamed: ivName.
        (e isClassSide
          ifTrue: [ (Smalltalk at: e instanceSide name) classSide ]
          ifFalse: [ Smalltalk at: e name ]) removeInstVarNamed: ivName ]
]

{ #category : 'tests' }
ClassHierarchyTest >> testObjectFormatInstSize [
	| offending |
	"check that #instSize is in sync with the layout of the class"
	offending := SystemNavigation default allBehaviors reject: [ :cls |
		cls instSize = cls classLayout fieldSize].
	self assertCollection: offending hasSameElements: {}
]

{ #category : 'tests' }
ClassHierarchyTest >> testSubclassInstVar [

	| subclasses |
	SystemNavigation new allClassesDo: [ :cls |
		subclasses := cls subclasses.
		self deny: subclasses isNil.
		self assert: subclasses asIdentitySet size equals: subclasses size.
		subclasses do: [ :subclass | self assert: subclass superclass identicalTo: cls ] ]
]

{ #category : 'tests' }
ClassHierarchyTest >> testSubclasses [
	" self class fixSubclasses "

	| subclassesOfSuperclass |
	subclassesOfSuperclass := IdentityDictionary new.
	SystemNavigation new allClassesDo: [ :cls |
		self
			assert: (cls superclass isNil or: [ (subclassesOfSuperclass at: cls superclass ifAbsentPut: [ cls superclass subclasses asIdentitySet ]) includes: cls ])
			description: [ cls name , ' is not in ' , (cls superclass ifNotNil: [ :superclass | superclass name ] ifNil: [ 'nil' ]) , '''s subclasses' ] ]
]
