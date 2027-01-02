Class {
	#name : 'ReFixtureForTest',
	#superclass : 'Object',
	#category : 'Renraku-Tests-Resources',
	#package : 'Renraku-Tests',
	#tag : 'Resources'
}

{ #category : 'wrong protocol' }
ReFixtureForTest >> methodInWrongProtocol [

	^ 1
]

{ #category : 'accessing' }
ReFixtureForTest >> methodInRightProtocol [

	^ 1
]

{ #category : 'accessing' }
ReFixtureForTest >> methodToRewrite [

	^ 1 yourself yourself
]
