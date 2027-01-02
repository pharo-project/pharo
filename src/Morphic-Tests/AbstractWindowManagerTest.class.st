Class {
	#name : 'AbstractWindowManagerTest',
	#superclass : 'MorphicTestCase',
	#instVars : [
		'manager'
	],
	#category : 'Morphic-Tests',
	#package : 'Morphic-Tests'
}

{ #category : 'running' }
AbstractWindowManagerTest >> setUp [

	super setUp.
	manager := MorphicWindowManager new
]

{ #category : 'running' }
AbstractWindowManagerTest >> tearDown [ 

	manager ensureDeleteAll.
	super tearDown

	
]
