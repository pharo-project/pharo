"
I am a class with variables of all kinds, for the tests of the conversion of Monticello definitions to Ring
"
Class {
	#name : 'RGMCMockClass',
	#superclass : 'Object',
	#instVars : [
		'ivar'
	],
	#classVars : [
		'CVar'
	],
	#pools : [
		'RGMCMockPool'
	],
	#classInstVars : [
		'ciVar'
	],
	#category : 'Ring-Monticello-Tests-Mocks',
	#package : 'Ring-Monticello-Tests',
	#tag : 'Mocks'
}

{ #category : 'class initialization' }
RGMCMockClass class >> initialize [

	<ignoreUnusedVariables: #( ciVar )>
]

{ #category : 'initialization' }
RGMCMockClass >> initialize [

	<ignoreUnusedVariables: #( ivar )>
	<ignoreUnusedClassVariables: #( CVar )>
	super initialize
]
