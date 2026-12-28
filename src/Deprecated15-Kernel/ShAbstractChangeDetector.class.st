"
I am not used anymore: a class modification compares the old and the new classes once, in ShClassChange.

My subclasses and I are empty. We stay so that the code that refers to us still loads.
Our slots are not used either. They stay because an image that loads this version runs us while it loads us.
"
Class {
	#name : 'ShAbstractChangeDetector',
	#superclass : 'Object',
	#instVars : [
		'builder'
	],
	#category : 'Deprecated15-Kernel',
	#package : 'Deprecated15-Kernel'
}

{ #category : 'testing' }
ShAbstractChangeDetector class >> isDeprecated [

	^ true
]

{ #category : 'initialization' }
ShAbstractChangeDetector >> initialize [
	"My slot stays unused until I am removed: see my class comment"

	<ignoreUnusedVariables: #( #builder )>
	super initialize
]
