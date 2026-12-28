"
I am not used anymore: see ShAbstractChangeDetector.
"
Class {
	#name : 'ShAbstractClassChangeDetector',
	#superclass : 'ShAbstractChangeDetector',
	#instVars : [
		'oldValue',
		'newValue',
		'builderAccessor',
		'classAccessor',
		'comparer'
	],
	#category : 'Deprecated15-Kernel',
	#package : 'Deprecated15-Kernel'
}

{ #category : 'initialization' }
ShAbstractClassChangeDetector >> initialize [
	"My slots stay unused until I am removed: see the comment of ShAbstractChangeDetector"

	<ignoreUnusedVariables: #( #oldValue #newValue #builderAccessor #classAccessor #comparer )>
	super initialize
]
