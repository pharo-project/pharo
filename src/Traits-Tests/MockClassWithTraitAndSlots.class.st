"
A class with a trait and slots, for the examples of the class definition printers
"
Class {
	#name : 'MockClassWithTraitAndSlots',
	#superclass : 'Object',
	#traits : 'TMockTrait',
	#classTraits : 'TMockTrait classTrait',
	#instVars : [
		'first',
		'second',
		'third'
	],
	#category : 'Traits-Tests-Mocks',
	#package : 'Traits-Tests',
	#tag : 'Mocks'
}

{ #category : 'initialization' }
MockClassWithTraitAndSlots >> initialize [

	<ignoreUnusedVariables: #( first second third )>
	super initialize
]
