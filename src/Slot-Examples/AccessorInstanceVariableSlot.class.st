"
NOTE: this is an example of what can be done with Slots. It is *not* an example of what *should* be done with Slots.

I am a slot that compiles accessor methods in the Class that it is installed in.

This example shows how Slots can change the class that they are part of.
"
Class {
	#name : 'AccessorInstanceVariableSlot',
	#superclass : 'InstanceVariableSlot',
	#category : 'Slot-Examples-Base',
	#package : 'Slot-Examples',
	#tag : 'Base'
}

{ #category : 'class building' }
AccessorInstanceVariableSlot >> installingIn: aClass [
	| reader writer |

	reader := String streamContents: [ :str |
		str
			nextPutAll: self name;
			newLine;
			tab;
			nextPutAll: ' ^';
			nextPutAll: self name.
		 ].
	writer := String streamContents: [ :str |
		str
			nextPutAll: self name;
			nextPutAll: ': anObject';
			newLine;
			tab;
			nextPutAll: self name;
			nextPutAll: ':= anObject.'.
		].
	aClass compile: reader classified: 'accessing'.
	aClass compile: writer classified: 'accessing'
]
