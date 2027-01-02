"
I respect ReNoPrintStringInPrintOnRule.
"
Class {
	#name : 'RePrintInPrintOnFixture',
	#superclass : 'Object',
	#category : 'General-Rules-Tests-Optimization',
	#package : 'General-Rules-Tests',
	#tag : 'Optimization'
}

{ #category : 'printing' }
RePrintInPrintOnFixture >> printOn: aStream [

	aStream print: #( 'one' 'two' )
]
