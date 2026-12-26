Class {
	#name : 'ExternalAddressTest',
	#superclass : 'TestCase',
	#category : 'UnifiedFFI-Tests-Tests',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
ExternalAddressTest >> testReplaceWithEndOfByteArray [

	| address |
	address := ExternalAddress allocate: 8.
	[
		address
			replaceFrom: 1
			to: 2
			with: #[ 1 2 3 4 ]
			startingAt: 3.
		self assert: (address copyFrom: 1 to: 2) equals: #[ 3 4 ] ] ensure: [ address free ]
]

{ #category : 'tests' }
ExternalAddressTest >> testReplaceWithMiddleOfByteArray [

	| address |
	address := ExternalAddress allocate: 8.
	[
		address
			replaceFrom: 1
			to: 2
			with: #[ 1 2 3 4 ]
			startingAt: 2.
		self assert: (address copyFrom: 1 to: 2) equals: #[ 2 3 ] ] ensure: [ address free ]
]
