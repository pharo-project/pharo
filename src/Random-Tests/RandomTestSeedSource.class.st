"
I am a seed source for the tests of Random class >> #seedSource:. I answer the seeds I was given one after the other with #nextSeed, then nil, which leaves a generator to the clock. My queue is safe when other processes create generators while I am in place.
"
Class {
	#name : 'RandomTestSeedSource',
	#superclass : 'Object',
	#instVars : [
		'seeds'
	],
	#category : 'Random-Tests',
	#package : 'Random-Tests'
}

{ #category : 'instance creation' }
RandomTestSeedSource class >> seeds: aCollection [

	^ self new
		  seeds: aCollection;
		  yourself
]

{ #category : 'accessing' }
RandomTestSeedSource >> nextSeed [
	"Answer the next seed, or nil when all seeds were answered"

	^ seeds nextOrNil
]

{ #category : 'accessing' }
RandomTestSeedSource >> remaining [
	"Answer how many seeds are left"

	^ seeds size
]

{ #category : 'initialization' }
RandomTestSeedSource >> seeds: aCollection [

	seeds := SharedQueue new.
	aCollection do: [ :each | seeds nextPut: each ]
]
