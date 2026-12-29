"
I'm the base class for ""stream compressor"". For example, my subclass `GZipWriteStream` can compress a stream contents using gzip algorithm.

### Examples

```
gzData := String streamContents: [:aStream|
         (GZipWriteStream on: aStream)
                nextPutAll: 'Some data to be gzipped';
                close. ].
Transcript 
        show: gzData; 
        cr;
        show: (GZipReadStream on: gzData) upToEnd;
        cr.
```
See `InflateStream`
"
Class {
	#name : 'DeflateStream',
	#superclass : 'WriteStream',
	#instVars : [
		'hashHead',
		'hashTail',
		'hashValue',
		'blockPosition',
		'blockStart',
		'level'
	],
	#pools : [
		'ZipConstants'
	],
	#category : 'Compression-Streams',
	#package : 'Compression',
	#tag : 'Streams'
}

{ #category : 'instance creation' }
DeflateStream class >> levelParameters [
	"For each level from 1 to 9: the maximum number of hash chains to traverse and the length of a match considered good enough to stop searching (chain and nice_length of zlib's configuration_table)"

	^ #( #( 4 8 ) #( 8 16 ) #( 32 32 ) #( 16 16 ) #( 32 32 ) #( 128 128 ) #( 256 128 ) #( 1024 258 ) #( 4096 258 ) )
]

{ #category : 'instance creation' }
DeflateStream class >> on: aCollectionOrStream level: anInteger [
	"Answer a stream compressing with the level anInteger, from 0 (no compression, fastest) to 9 (best compression, slowest), as in zlib. The default is 9."

	^ (self on: aCollectionOrStream)
		  level: anInteger;
		  yourself
]

{ #category : 'deflating' }
DeflateStream >> compare: here with: matchPos min: minLength [
	"Compare the two strings and return the length of matching characters.
	minLength is a lower bound for match lengths that will be accepted.
	Note: here and matchPos are zero based."
	| length |
	"First test if we can actually get longer than minLength"
	(collection at: here+minLength+1) = (collection at: matchPos+minLength+1)
		ifFalse:[^0].
	(collection at: here+minLength) = (collection at: matchPos+minLength)
		ifFalse:[^0].
	"Then test if we have an initial match at all"
	(collection at: here+1) = (collection at: matchPos+1)
		ifFalse:[^0].
	(collection at: here+2) = (collection at: matchPos+2)
		ifFalse:[^1].
	"Finally do the real comparison"
	length := 3.
	[length <= MaxMatch and:[
		(collection at: here+length) = (collection at: matchPos+length)]]
			whileTrue:[length := length + 1].
	^length - 1
]

{ #category : 'deflating' }
DeflateStream >> deflateBlock [
	"Deflate the current contents of the stream"

	| flushNeeded lastIndex |
	blockStart ifNil: [ "One time initialization for the first block"
			1 to: MinMatch - 1 do: [ :i | self updateHashAt: i ].
			blockStart := 0 ].

	[ blockPosition < position ] whileTrue: [
			position + MaxMatch + 1 > writeLimit
				ifTrue: [ lastIndex := writeLimit - MaxMatch - 1 ]
				ifFalse: [ lastIndex := position ].
			flushNeeded := self level = 0
				               ifTrue: [ self encodeLiterals: lastIndex - 1 ]
				               ifFalse: [ self deflateBlock: lastIndex - 1 chainLength: self hashChainLength goodMatch: self goodMatchLength ].
			flushNeeded ifTrue: [
					self flushBlock.
					blockStart := blockPosition ].
			"Make room for more data"
			self moveContentsToFront ]
]

{ #category : 'deflating' }
DeflateStream >> deflateBlock: lastIndex chainLength: chainLength goodMatch: goodMatch [
	"Continue deflating the receiver's collection from blockPosition to lastIndex.
	Note that lastIndex must be at least MaxMatch away from the end of collection"
	| here matchResult flushNeeded hereMatch hereLength newMatch newLength hasMatch |
	blockPosition > lastIndex ifTrue:[^false]. "Nothing to deflate"
	hasMatch := false.
	here := blockPosition.
	[here <= lastIndex] whileTrue:[
		hasMatch ifFalse:[
			"Find the first match"
			matchResult := self findMatch: here
								lastLength: MinMatch-1
								lastMatch: here
								chainLength: chainLength
								goodMatch: goodMatch.
			self insertStringAt: here. "update hash table"
			hereMatch := matchResult bitAnd: 16rFFFF.
			hereLength := matchResult bitShift: -16].

		"Look ahead if there is a better match at the next position"
		matchResult := self findMatch: here+1
							lastLength: hereLength
							lastMatch: hereMatch
							chainLength: chainLength
							goodMatch: goodMatch.
		newMatch := matchResult bitAnd: 16rFFFF.
		newLength := matchResult bitShift: -16.

		"Now check if the next match is better than the current one.
		If not, output the current match (provided that the current match
		is at least MinMatch long)"
		(hereLength >= newLength and:[hereLength >= MinMatch]) ifTrue:[
			[self validateMatchAt: here
							from: hereMatch to: hereMatch + hereLength - 1] assert.
			"Encode the current match"
			flushNeeded := self
				encodeMatch: hereLength
				distance: here - hereMatch.
			"Insert all strings up to the end of the current match.
			Note: The first string has already been inserted."
			1 to: hereLength-1 do:[:i| self insertStringAt: (here := here + 1)].
			hasMatch := false.
			here := here + 1.
		] ifFalse:[
			"Either the next match is better than the current one or we didn't
			have a good match after all (e.g., current match length < MinMatch).
			Output a single literal."
			flushNeeded := self encodeLiteral: (collection byteAt: (here + 1)).
			here := here + 1.
			(here <= lastIndex and:[flushNeeded not]) ifTrue:[
				"Cache the results for the next round"
				self insertStringAt: here.
				hasMatch := true.
				hereMatch := newMatch.
				hereLength := newLength].
		].
		flushNeeded ifTrue:[blockPosition := here. ^true].
	].
	blockPosition := here.
	^false
]

{ #category : 'encoding' }
DeflateStream >> encodeLiteral: literal [
	"Encode the given literal.
	Return true if the current block needs to be flushed."
	^false
]

{ #category : 'deflating' }
DeflateStream >> encodeLiterals: lastIndex [
	"Level 0: encode the receiver's collection from blockPosition to lastIndex as literals, without looking for matches, so that a block holds at most as many bytes as literals and can be stored"

	| flushNeeded |
	[ blockPosition <= lastIndex ] whileTrue: [
			flushNeeded := self encodeLiteral: (collection byteAt: blockPosition + 1).
			blockPosition := blockPosition + 1.
			flushNeeded ifTrue: [ ^ true ] ].
	^ false
]

{ #category : 'encoding' }
DeflateStream >> encodeMatch: matchLength distance: matchDistance [
	"Encode a match of the given length and distance.
	Return true if the current block should be flushed."
	^false
]

{ #category : 'deflating' }
DeflateStream >> findMatch: here lastLength: lastLength lastMatch: lastMatch chainLength: maxChainLength goodMatch: goodMatch [
	"Find the longest match for the string starting at here.
	If there is no match longer than lastLength return lastMatch/lastLength.
	Traverse at most maxChainLength entries in the hash table.
	Stop if a match of at least goodMatch size has been found."
	| matchResult matchPos distance chainLength limit bestLength length |
	"Compute the default match result"
	matchResult := (lastLength bitShift: 16) bitOr: lastMatch.

	"There is no way to find a better match than MaxMatch"
	lastLength >= MaxMatch ifTrue:[^matchResult].

	"Start position for searches"
	matchPos := hashHead at: (self updateHashAt: here + MinMatch) + 1.

	"Compute the distance to the (possible) match"
	distance := here - matchPos.

	"Note: It is required that 0 < distance < MaxDistance"
	(distance > 0 and:[distance < MaxDistance]) ifFalse:[^matchResult].

	chainLength := maxChainLength.	"Max. nr of match chain to search"
	here > MaxDistance	"Limit for matches that are too old"
		ifTrue:[limit := here - MaxDistance]
		ifFalse:[limit := 0].

	"Best match length so far (current match must be larger to take effect)"
	bestLength := lastLength.

	["Compare the current string with the string at match position"
	length := self compare: here with: matchPos min: bestLength.
	"Truncate accidental matches beyound stream position"
	(here + length > position) ifTrue:[length := position - here].
	"Ignore very small matches if they are too far away"
	(length = MinMatch and:[(here - matchPos) > (MaxDistance // 4)])
		ifTrue:[length := MinMatch - 1].
	length > bestLength ifTrue:["We have a new (better) match than before"
		"Compute the new match result"
		matchResult := (length bitShift: 16) bitOr: matchPos.
		bestLength := length.
		"There is no way to find a better match than MaxMatch"
		bestLength >= MaxMatch ifTrue:[^matchResult].
		"But we may have a good, fast match"
		bestLength > goodMatch ifTrue:[^matchResult].
	].
	(chainLength := chainLength - 1) > 0] whileTrue:[
		"Compare with previous entry in hash chain"
		matchPos := hashTail at: (matchPos bitAnd: WindowMask) + 1.
		matchPos <= limit ifTrue:[^matchResult]. "Match position is too old"
	].
	^matchResult
]

{ #category : 'initialization' }
DeflateStream >> flush [
	"Force compression"
	self deflateBlock
]

{ #category : 'deflating' }
DeflateStream >> flushBlock [
	"Flush a deflated block"
]

{ #category : 'deflating' }
DeflateStream >> goodMatchLength [
	"Return the length that is considered to be a 'good' match.
	Higher values will result in better compression but take more time."

	^ (self class levelParameters at: (self level max: 1)) last
]

{ #category : 'deflating' }
DeflateStream >> hashChainLength [
	"Return the max. number of hash chains to traverse.
	Higher values will result in better compression but take more time."

	^ (self class levelParameters at: (self level max: 1)) first
]

{ #category : 'initialization' }
DeflateStream >> initialize [
	super initialize.
	blockPosition := 0.
	hashValue := 0.
	self initializeHashTables
]

{ #category : 'initialization' }
DeflateStream >> initializeHashTables [
	hashHead := WordArray new: 1 << HashBits.
	hashTail := WordArray new: WindowSize
]

{ #category : 'deflating' }
DeflateStream >> insertStringAt: here [
	"Insert the string at the given start position into the hash table.
	Note: The hash value is updated starting at MinMatch-1 since
	all strings before have already been inserted into the hash table
	(and the hash value is updated as well)."
	| prevEntry |
	hashValue := self updateHashAt: (here + MinMatch).
	prevEntry := hashHead at: hashValue+1.
	hashHead at: hashValue+1 put: here.
	hashTail at: (here bitAnd: WindowMask)+1 put: prevEntry
]

{ #category : 'accessing' }
DeflateStream >> level [
	"Answer the compression level, from 0 (no compression) to 9 (best compression)"

	^ level ifNil: [ 9 ]
]

{ #category : 'accessing' }
DeflateStream >> level: anInteger [
	"Set the compression level, from 0 (no compression, fastest) to 9 (best compression, slowest), as in zlib. It must be set before writing data."

	(anInteger isInteger and: [ anInteger between: 0 and: 9 ]) ifFalse: [
		^ self error: 'compression level must be between 0 and 9, not ' , anInteger printString ].
	level := anInteger
]

{ #category : 'private' }
DeflateStream >> moveContentsToFront [
	"Move the contents of the receiver to the front"
	| delta |
	delta := (blockPosition - WindowSize).
	delta <= 0 ifTrue:[^self].
	"Move collection"
	collection
		replaceFrom: 1
		to: collection size - delta
		with: collection
		startingAt: delta+1.
	position := position - delta.
	"Move hash table entries"
	blockPosition := blockPosition - delta.
	blockStart := blockStart - delta.
	self updateHashTable: hashHead delta: delta.
	self updateHashTable: hashTail delta: delta
]

{ #category : 'accessing' }
DeflateStream >> next: bytesCount putAll: aCollection startingAt: startIndex [
	| start count max |
	aCollection species = collection species
		ifFalse:[
			aCollection do:[:ch| self nextPut: ch].
			^ aCollection].
	start := startIndex.
	count := bytesCount.
	[count = 0] whileFalse:[
		position = writeLimit ifTrue:[self deflateBlock].
		max := writeLimit - position.
		max > count ifTrue:[max := count].
		collection replaceFrom: position+1
			to: position+max
			with: aCollection
			startingAt: start.
		start := start + max.
		count := count - max.
		position := position + max].
	^ aCollection
]

{ #category : 'accessing' }
DeflateStream >> nextBytesPutAll: aCollection [
	"The raw copy of WriteStream>>#nextBytesPutAll: would bypass the deflating of full blocks done by #nextPutAll:."

	^ self nextPutAll: aCollection
]

{ #category : 'accessing' }
DeflateStream >> nextPutAll: aCollection [
	^ self next: aCollection size putAll: aCollection startingAt: 1
]

{ #category : 'initialization' }
DeflateStream >> on: aCollection [
	self initialize.
	super on: (aCollection species new: WindowSize * 2)
]

{ #category : 'initialization' }
DeflateStream >> on: aCollection from: firstIndex to: lastIndex [
	"Not for DeflateStreams please"
	^self shouldNotImplement
]

{ #category : 'accessing' }
DeflateStream >> pastEndPut: anObject [
	self deflateBlock.
	^self nextPut: anObject
]

{ #category : 'deflating' }
DeflateStream >> updateHash: nextValue [
	"Update the running hash value based on the next input byte.
	Return the new updated hash value."
	^((hashValue bitShift: HashShift) bitXor: nextValue) bitAnd: HashMask
]

{ #category : 'deflating' }
DeflateStream >> updateHashAt: here [
	"Update the hash value at position here (one based)"
	^self updateHash: (collection byteAt: here)
]

{ #category : 'private' }
DeflateStream >> updateHashTable: table delta: delta [
	| pos |
	1 to: table size do:[:i|
		"Discard entries that are out of range"
		(pos := table at: i) >= delta
			ifTrue:[table at: i put: pos - delta]
			ifFalse:[table at: i put: 0]]
]

{ #category : 'deflating' }
DeflateStream >> validateMatchAt: pos from: startPos to: endPos [
	| here |
	here := pos.
	startPos+1 to: endPos+1 do:[:i|
		(collection at: i) = (collection at: (here := here + 1))
			ifFalse:[^self error:'Not a match']].
	^true
]
