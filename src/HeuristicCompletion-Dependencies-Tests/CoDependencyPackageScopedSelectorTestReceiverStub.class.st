Class {
	#name : 'CoDependencyPackageScopedSelectorTestReceiverStub',
	#superclass : 'Object',
	#instVars : [
		'isVariable'
	],
	#category : 'HeuristicCompletion-Dependencies-Tests-Mocks',
	#package : 'HeuristicCompletion-Dependencies-Tests',
	#tag : 'Mocks'
}

{ #category : 'accessing' }
CoDependencyPackageScopedSelectorTestReceiverStub class >> variable [

    ^ self new
          beVariable;
          yourself
]

{ #category : 'configuring' }
CoDependencyPackageScopedSelectorTestReceiverStub >> beVariable [

    isVariable := true
]

{ #category : 'testing' }
CoDependencyPackageScopedSelectorTestReceiverStub >> isVariable [

    ^ isVariable = true
]
