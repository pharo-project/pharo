"
I am not used anymore: a class modification compares the old and the new classes once, in ShClassChange.

My subclasses and I are empty. We stay so that the code that refers to us still loads.
"
Class {
	#name : 'ShAbstractChangeDetector',
	#superclass : 'Object',
	#category : 'Deprecated15-Kernel',
	#package : 'Deprecated15-Kernel'
}

{ #category : 'testing' }
ShAbstractChangeDetector class >> isDeprecated [

	^ true
]
