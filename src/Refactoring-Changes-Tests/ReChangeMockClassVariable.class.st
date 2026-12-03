"
I am a class variable of my own kind, with an argument, my tag. ReChangeTest checks that a change to a class variable keeps its kind and its argument.
"
Class {
	#name : 'ReChangeMockClassVariable',
	#superclass : 'ClassVariable',
	#instVars : [
		'tag'
	],
	#category : 'Refactoring-Changes-Tests',
	#package : 'Refactoring-Changes-Tests'
}

{ #category : 'instance creation' }
ReChangeMockClassVariable class >> named: aSymbol tag: anObject [

	^ (self named: aSymbol)
		  tag: anObject;
		  yourself
]

{ #category : 'accessing' }
ReChangeMockClassVariable >> tag [

	^ tag
]

{ #category : 'accessing' }
ReChangeMockClassVariable >> tag: anObject [

	tag := anObject
]
