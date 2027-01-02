"
This Random Number Generator is an implementation of a Permuted Congruential Generator (https://www.pcg-random.org/index.html)

If you just want a quick random integer, use:
		10 atRandom
Every integer interval can give a random number:
		(6 to: 12) atRandom
SequenceableCollections can give randomly selected elements:
		'pick one of these letters randomly' atRandom
SequenceableCollections also respond to shuffled, as in:
		(\$A to: \$Z) shuffled

The correct way to use class Random is to store one in an instance or class variable:
		myGenerator := Random new.
Then use it every time you need another number between 0.0 and 1.0 (excluding)
		myGenerator next
You can also generate a positive integer
		myGenerator nextInteger: 10

For tests, simulations and other runs that have to be reproducible, an object can answer the seed of every generator created with #new:
		Random seedSource: aSeedSource.
The seed source has to understand #nextSeed and answer an integer, or nil to leave that generator to the clock. Without a seed source (nil) every new generator is seeded from the clock. Random seed: is not affected by it.
The seed source is dropped when the image starts, so that the copies of a saved image do not all draw the same numbers. It stays when the image is only saved in the running image. Set it again after the start if it is still needed.


The implementation used here is the minimal implementation:

```c
// *Really* minimal PCG32 code / (c) 2014 M.E. O'Neill / pcg-random.org
// Licensed under Apache License 2.0 (NO WARRANTY, etc. see website)

typedef struct { uint64_t state;  uint64_t inc; } pcg32_random_t;

uint32_t pcg32_random_r(pcg32_random_t* rng)
{
    uint64_t oldstate = rng->state;
    // Advance internal state
    rng->state = oldstate * 6364136223846793005ULL + (rng->inc|1);
    // Calculate output function (XSH RR), uses old state for max ILP
    uint32_t xorshifted = ((oldstate >> 18u) ^ oldstate) >> 27u;
    uint32_t rot = oldstate >> 59u;
    return (xorshifted >> rot) | (xorshifted << ((-rot) & 31));
}
```

@TechReport{oneill:pcg2014,
title = ""PCG: A Family of Simple Fast Space-Efficient Statistically Good Algorithms for Random Number Generation"",
author = ""Melissa E. O'Neill"",
institution = ""Harvey Mudd College"",
address = ""Claremont, CA"",
number = ""HMC-CS-2014-0905"",
year = ""2014"",
month = Sep,
xurl = ""https://www.cs.hmc.edu/tr/hmc-cs-2014-0905.pdf"",
}
"
Class {
	#name : 'Random',
	#superclass : 'Object',
	#instVars : [
		'state',
		'seed'
	],
	#classVars : [
		'SeedSource'
	],
	#category : 'Random-Core-Base',
	#package : 'Random-Core',
	#tag : 'Base'
}

{ #category : 'class initialization' }
Random class >> initialize [

	SessionManager default registerSystemClassNamed: self name
]

{ #category : 'instance creation' }
Random class >> new [
	"Answer a generator seeded by the seed source, or from the clock when there is none or it answers nil"

	| random seed |
	random := super new.
	seed := SeedSource ifNotNil: [ :source | source nextSeed ].
	seed
		ifNil: [ random useClockBasedSeed ]
		ifNotNil: [ random seed: seed ].
	^ random
]

{ #category : 'private' }
Random class >> primitiveRandomNumber: stateArray [
	"Answer a random Float in the interval [0 to 1)."

	| count returnValue |
	returnValue := stateArray at: 1.

	count := returnValue >> 59.

	stateArray
		at: 1
		put:
			(returnValue * 6364136223846793005 + 1442695040888963407 bitAnd:
				 16rFFFFFFFFFFFFFFFF).

	returnValue := returnValue >> 18 bitXor: returnValue.

	returnValue := returnValue >> 27 bitAnd: 16rFFFFFFFF.
	^ (returnValue >> count bitOr:
		   returnValue << (count negated bitAnd: 31)) bitAnd: 16r7FFFFFFF
]

{ #category : 'instance creation' }
Random class >> seed: anInteger [
	"We use the super to avoid a double initialization of the seed that would slow down the random instantiation."

	^ super new
		  seed: anInteger;
		  yourself
]

{ #category : 'accessing' }
Random class >> seedSource [
	"Answer the object that answers the seed of a new generator, or nil when new generators are seeded from the clock. It is dropped when the image starts, see #seedSource:."

	^ SeedSource
]

{ #category : 'accessing' }
Random class >> seedSource: anObject [
	"Let anObject answer the seed of every generator created with #new. It has to understand #nextSeed and answer an integer, or nil to leave that generator to the clock. nil here brings the clock back for all.
	The seed source does not survive an image start: it is dropped by #startUp: when the image resumes, so that the copies of a saved image do not all draw the same numbers. It does survive a save in the running image."

	SeedSource := anObject
]

{ #category : 'system startup' }
Random class >> startUp: resuming [
	"Drop the seed source when the image really starts: it survives the save, so every copy of the image would seed its generators from the same source. A save in the running image does not resume, the source stays. Go on with the inherited behavior, so that the subclasses (SharedRandom) get their #startUp."

	resuming ifTrue: [ SeedSource := nil ].
	^ super startUp: resuming
]

{ #category : 'initialization' }
Random >> initialize [

	super initialize.
	state := DoubleWordArray new: 1
]

{ #category : 'accessing' }
Random >> maxValue [
	^16r7FFFFFFF
]

{ #category : 'accessing' }
Random >> next [
	"Answer a random Float in the interval [0 to 1)."

	^ (self privateNextValue asFloat / (self maxValue + 1) ) 
]

{ #category : 'accessing' }
Random >> next: anInteger [
	^ self next: anInteger into: (Array new: anInteger)
]

{ #category : 'accessing' }
Random >> next: anInteger into: anArray [
	1 to: anInteger do: [:index | anArray at: index put: self next].
	^ anArray
]

{ #category : 'accessing' }
Random >> nextBetween: lowerBound and: higherBound [
	"Answer a random float number from the range [lowerBound, higherBound)"
	^ lowerBound + (self next * (higherBound - lowerBound))
]

{ #category : 'accessing' }
Random >> nextInteger: anInteger [
	"Answer a random integer in the interval [1, anInteger].
	Handle large numbers too."

	anInteger strictlyPositive ifFalse: [
		self error: 'Range must be positive' ].

	anInteger > (self maxValue + 1) ifTrue: [
		^ self nextLargeInteger: anInteger ].

	^ (self privateNextValue / (self maxValue + 1) * anInteger) truncated
	  + 1
]

{ #category : 'accessing' }
Random >> nextIntegerBetween: lowerBound and: higherBound [
	"Answer a random integer number from the inclusive range [lowerBound, higherBound]"
	^ lowerBound + (self nextInteger: (higherBound - lowerBound + 1)) - 1
]

{ #category : 'private' }
Random >> nextLargeInteger: anInteger [
	"Answer a uniformly distributed random integer in [1, anInteger] when anInteger exceeds maxValue + 1,
	by assembling enough random chunks to cover (anInteger - 1) highBit bits with rejection sampling."

	| limit bitCount chunkBits result remainingBits |
	limit := anInteger - 1.
	bitCount := limit highBit.
	chunkBits := self maxValue highBit.
	[
		result := 0.
		remainingBits := bitCount.
		[ remainingBits > chunkBits ] whileTrue: [
			result := (result bitShift: chunkBits) + self privateNextValue.
			remainingBits := remainingBits - chunkBits ].
		result := (result bitShift: remainingBits)
		          + (self privateNextValue bitShift: remainingBits - chunkBits).
		result <= limit ] whileFalse.
	^ result + 1
]

{ #category : 'accessing' }
Random >> nextNormal [
	"Answer a random Float of the standard normal distribution (mean 0, standard deviation 1), using the Box-Muller transform of two uniform values. The first one is in (0 to 1], since the logarithm of 0 is not defined."

	| u1 u2 |
	u1 := 1 - self next.
	u2 := self next.
	^ (-2 * u1 ln) sqrt * (2 * Float pi * u2) cos
]

{ #category : 'accessing' }
Random >> nextNormalMean: aMean deviation: aDeviation [
	"Answer a random Float of the normal distribution with aMean as mean and aDeviation as standard deviation."

	^ aMean + (aDeviation * self nextNormal)
]

{ #category : 'private' }
Random >> privateNextValue [
	"Answer a random Float in the interval [0 to 1)."

	^ self class primitiveRandomNumber: state
]

{ #category : 'private' }
Random >> seed [
	"Since [1] says...
	    'After initialization the ideal solution is to hide seed from the user'
	...this method is placed in the 'private' protocol. Perhaps it sould even be deleted."
	^ seed
]

{ #category : 'initialization' }
Random >> seed: aNumber [
	"Refer #privateNextSeed and [1], seed should be positive and less than m"
	seed := aNumber asInteger.
	self setStateFromSeed.
]

{ #category : 'initialization' }
Random >> setStateFromSeed [

	state at: 1 put: (seed + 1442695040888963407 bitAnd: 16rFFFFFFFFFFFFFFFF).
	self class primitiveRandomNumber: state
]

{ #category : 'accessing' }
Random >> state [

	^ state
]

{ #category : 'initialization' }
Random >> useClockBasedSeed [
	"Set a reasonable Park-Miller starting seed [1] based on the microsecond clock, which, unlike the millisecond clock, does not restart with the VM: copies of one saved image started at different times seed differently."

	[
		seed := (Time microsecondClockValue bitAnd: 16rFFFFFFFFFFFFFFFF) bitXor: self hash.
		seed = 0 ] whileTrue: [ "Try again if ever get a seed = 0" ].

	self setStateFromSeed
]

{ #category : 'initialization' }
Random >> useUnixRandomGeneratorSeed [
	"Try to seed the receiver using random bytes from a Unix OS' /dev/random.
	Return true if we succeeded, false otherwise.
	Note that this might block until the OS thinks it has enough entropy."

	^ [ (File named: '/dev/random') readStreamDo: [ :in |
			[ seed := (in next: 4) asInteger.
			seed isZero ] whileTrue. "Try again if we ever get a zero value"
			self setStateFromSeed.
			true ] ]
		on: Error
		do: [ false ]
]
