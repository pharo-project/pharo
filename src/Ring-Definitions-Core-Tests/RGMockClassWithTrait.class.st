"
I am a class that uses a trait, for the tests of the Ring definitions
"
Class {
	#name : 'RGMockClassWithTrait',
	#superclass : 'Object',
	#traits : 'TIsEmpty',
	#classTraits : 'TIsEmpty classTrait',
	#category : 'Ring-Definitions-Core-Tests-Mocks',
	#package : 'Ring-Definitions-Core-Tests',
	#tag : 'Mocks'
}

{ #category : 'deprecated' }
RGMockClassWithTrait >> deprecatedMessage [

	self deprecated: 'Deprecated method used by the tests' on: '' in: ''
]

{ #category : 'testing' }
RGMockClassWithTrait >> isEmpty [

	^ true
]
