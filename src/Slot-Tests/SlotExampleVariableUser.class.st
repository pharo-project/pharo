"
I am an example class with a class variable and a shared pool, for the tests of class variables
"
Class {
	#name : 'SlotExampleVariableUser',
	#superclass : 'Object',
	#classVars : [
		'ExampleVariable'
	],
	#pools : [
		'TestSharedPool'
	],
	#category : 'Slot-Tests-Data',
	#package : 'Slot-Tests',
	#tag : 'Data'
}

{ #category : 'accessing' }
SlotExampleVariableUser >> one [

	^ One
]
