Class {
	#name : 'OSWindowMorphicEventHandlerTest',
	#superclass : 'TestCase',
	#instVars : [
		'handler'
	],
	#category : 'OSWindow-Tests',
	#package : 'OSWindow-Tests'
}

{ #category : 'running' }
OSWindowMorphicEventHandlerTest >> setUp [

	super setUp.
	handler := OSWindowMorphicEventHandler for: self currentWorld
]

{ #category : 'tests' }
OSWindowMorphicEventHandlerTest >> testVisitMouseWheelEventDirections [

	self assert: (handler visitMouseWheelEvent: (self wheelEventHorizontal: 0 vertical: 1)) isUp.
	self assert: (handler visitMouseWheelEvent: (self wheelEventHorizontal: 0 vertical: -1)) isDown.
	self assert: (handler visitMouseWheelEvent: (self wheelEventHorizontal: 1 vertical: 0)) isLeft.
	self assert: (handler visitMouseWheelEvent: (self wheelEventHorizontal: -1 vertical: 0)) isRight
]

{ #category : 'tests' }
OSWindowMorphicEventHandlerTest >> testVisitMouseWheelEventZeroDeltasReturnsNil [

	self assert: (handler visitMouseWheelEvent: (self wheelEventHorizontal: 0 vertical: 0)) isNil
]

{ #category : 'helpers' }
OSWindowMorphicEventHandlerTest >> wheelEventHorizontal: horizontal vertical: vertical [

	^ OSMouseWheelEvent new
		  position: 10 @ 20;
		  scrollHorizontal: horizontal;
		  scrollVertical: vertical;
		  yourself
]
