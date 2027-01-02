"
I violate ReNoPrintStringInPrintOnRule.
"
Class {
	#name : 'RePrintStringInPrintOnFixture',
	#superclass : 'Object',
	#category : 'General-Rules-Tests-Optimization',
	#package : 'General-Rules-Tests',
	#tag : 'Optimization'
}

{ #category : 'printing' }
RePrintStringInPrintOnFixture >> printOn: aStream [

	aStream nextPutAll: #( 'one' 'two' ) printString
]
