"
I use the class variable of my superclass, for the tests of class variables
"
Class {
	#name : 'SlotExampleVariableUserSubclass',
	#superclass : 'SlotExampleVariableUser',
	#category : 'Slot-Tests-Data',
	#package : 'Slot-Tests',
	#tag : 'Data'
}

{ #category : 'accessing' }
SlotExampleVariableUserSubclass >> exampleVariable [

	^ ExampleVariable
]
