"
I am a resource that signals an error in its setUp. TestSuiteFailingResourceTest runs tests that need me.

	SimpleTestResourceFailing isAvailable ""signals the error""
"
Class {
	#name : 'SimpleTestResourceFailing',
	#superclass : 'SimpleTestResource',
	#category : 'SUnit-Tests-Resources',
	#package : 'SUnit-Tests',
	#tag : 'Resources'
}

{ #category : 'running' }
SimpleTestResourceFailing >> setUp [

	super setUp.
	self error: 'No such server'
]
