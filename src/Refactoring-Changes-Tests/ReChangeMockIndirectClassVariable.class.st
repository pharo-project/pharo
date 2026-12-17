"
I am a class variable that keeps its value in an array, as a WeakClassVariable keeps its value in a weak array. So my copies share my value. RBClassTest uses me to check that the model never writes into the variables it copies. WeakClassVariable is not in the packages that the Refactoring packages depend on.
"
Class {
	#name : 'ReChangeMockIndirectClassVariable',
	#superclass : 'ClassVariable',
	#category : 'Refactoring-Changes-Tests',
	#package : 'Refactoring-Changes-Tests'
}

{ #category : 'initialization' }
ReChangeMockIndirectClassVariable >> installingIn: aClass [
	"My value lives in an array, which my copies share"

	super write: (Array new: 1)
]

{ #category : 'meta-object-protocol' }
ReChangeMockIndirectClassVariable >> read [

	^ super read at: 1
]

{ #category : 'meta-object-protocol' }
ReChangeMockIndirectClassVariable >> write: aValue [

	^ super read at: 1 put: aValue
]
