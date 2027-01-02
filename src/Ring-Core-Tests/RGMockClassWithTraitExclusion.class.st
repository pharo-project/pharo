"
I am a class that uses a trait without one of its methods, for the tests of Ring
"
Class {
	#name : 'RGMockClassWithTraitExclusion',
	#superclass : 'Object',
	#traits : 'RGTestTrait + (RGMockTraitWithMethods - {#c})',
	#classTraits : 'RGTestTrait classTrait + RGMockTraitWithMethods classTrait',
	#category : 'Ring-Core-Tests-Mocks',
	#package : 'Ring-Core-Tests',
	#tag : 'Mocks'
}
