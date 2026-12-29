"
I am a test case that runs a block and needs the resources that I am given. TestSuiteNestedResourceTest builds suites with me:

	(SimpleBlockTestCase needing: { SimpleTestResourceA1 } do: [ SimpleTestResourceA1 current ]) run
"
Class {
	#name : 'SimpleBlockTestCase',
	#superclass : 'TestCase',
	#instVars : [
		'block',
		'neededResources'
	],
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'instance creation' }
SimpleBlockTestCase class >> needing: aCollection do: aBlock [

	^ (self selector: #runBlock)
		  setResources: aCollection block: aBlock;
		  yourself
]

{ #category : 'private' }
SimpleBlockTestCase >> instanceVariablesToKeep [
	"I can be run again, and my suite asks for my resources after I ran."

	^ super instanceVariablesToKeep , #( 'block' 'neededResources' )
]

{ #category : 'accessing' }
SimpleBlockTestCase >> resources [

	^ neededResources
]

{ #category : 'running' }
SimpleBlockTestCase >> runBlock [

	block value
]

{ #category : 'initialization' }
SimpleBlockTestCase >> setResources: aCollection block: aBlock [

	neededResources := aCollection.
	block := aBlock
]
