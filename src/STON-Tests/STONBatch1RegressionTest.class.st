"
Regression tests for STONWriter escape:with: on upper-octet characters (127..255), cyclic Associations, JSON-mode newline escaping with keepNewLines enabled, and STONReader reference indexing under acceptUnknownClasses.
"
Class {
	#name : 'STONBatch1RegressionTest',
	#superclass : 'TestCase',
	#category : 'STON-Tests-Writer',
	#package : 'STON-Tests',
	#tag : 'Writer'
}

{ #category : 'tests' }
STONBatch1RegressionTest >> testAcceptUnknownClassesPreservesReferenceIndices [

	| input result |
	input := '[NonExistentStonClassForTest{#a:1},Point[2,3],@2,@3]'.
	result := (STON reader on: input readStream)
		          acceptUnknownClasses: true;
		          next.
	self assert: result size equals: 4.
	self assert: (result first at: STON classNameKey) equals: #NonExistentStonClassForTest.
	self assert: result second equals: 2 @ 3.
	self assert: result third identicalTo: result first.
	self assert: result fourth identicalTo: result second
]

{ #category : 'tests' }
STONBatch1RegressionTest >> testCyclicAssociationIdentityPreservedWhenEnteredViaNonAssociationNode [

	| holder cyclicAssoc direct wrapped |
	holder := Array new: 2.
	cyclicAssoc := #k -> holder.
	holder
		at: 1 put: cyclicAssoc;
		at: 2 put: cyclicAssoc.

	direct := STON fromString: (STON toString: holder).
	self assert: direct first identicalTo: direct second.
	self assert: direct first value identicalTo: direct.

	wrapped := STON fromString: (STON toString: (#root -> holder)).
	self assert: wrapped key equals: #root.
	self assert: wrapped value first identicalTo: wrapped value second.
	self assert: wrapped value first value identicalTo: wrapped value
]

{ #category : 'tests' }
STONBatch1RegressionTest >> testCyclicAssociationRoundTripsAndHonorsErrorPolicy [

	| direct materialized indirect first second |
	direct := #self -> nil.
	direct value: direct.
	materialized := STON fromString: (STON toString: direct).
	self assert: materialized key equals: #self.
	self assert: materialized value identicalTo: materialized.

	first := #first -> nil.
	second := #second -> first.
	first value: second.
	indirect := STON fromString: (STON toString: first).
	self assert: indirect key equals: #first.
	self assert: indirect value key equals: #second.
	self assert: indirect value value identicalTo: indirect.

	self
		should: [
			String streamContents: [ :stream |
				(STON writer on: stream)
					referencePolicy: #error;
					nextPut: direct ] ]
		raise: STONWriterError
]

{ #category : 'tests' }
STONBatch1RegressionTest >> testEscapeWithSupportsUpperOctetCharacters [

	| text encoded |
	text := String
		        with: (Character value: 127)
		        with: (Character value: 233)
		        with: (Character value: 255).
	encoded := String streamContents: [ :stream |
		           (STON writer on: stream)
			           escape: (Character value: 127) with: '<DEL>';
			           escape: (Character value: 233) with: '<E9>';
			           escape: (Character value: 255) with: '<FF>';
			           nextPut: text ].
	self assert: encoded equals: '''<DEL><E9><FF>'''
]

{ #category : 'tests' }
STONBatch1RegressionTest >> testJsonModeEscapesNewlinesEvenWhenKeepNewLinesIsTrue [

	| input json parsed |
	input := 'line1' , String crlf , 'line2' , String lf , 'line3'.
	json := String streamContents: [ :stream |
		        (STON writer on: stream)
			        jsonMode: true;
			        keepNewLines: true;
			        nextPut: input ].
	self deny: (json includes: Character cr).
	self deny: (json includes: Character lf).
	parsed := STONJSON fromString: json.
	self assert: parsed equals: input
]

{ #category : 'tests' }
STONBatch1RegressionTest >> testLinearCycleScanHonorsCustomStonOnAndScalesToDeepAndSharedGraphs [

	| chain sharedArray sharingAssocs chainMs sharedMs customClass omittedHolder syntheticHolder cyclicOmitted cyclicSynthetic |
	chain := #leaf -> 0.
	1 to: 2000 do: [ :i | chain := i -> chain ].
	chainMs := [ self assert: (STON toString: chain) isNotEmpty ] timeToRun asMilliSeconds.
	self assert: chainMs < 500.

	sharedArray := (1 to: 10000) asArray.
	sharingAssocs := (1 to: 200) collect: [ :i | i -> sharedArray ].
	sharedMs := [ self assert: (STON toString: sharingAssocs) isNotEmpty ] timeToRun asMilliSeconds.
	self assert: sharedMs < 500.

	"Custom stonOn: that omits an ivar containing a cyclic association does not force Association{...} on outer association"
	customClass := Object newAnonymousSubclass.
	customClass addInstVarNamed: 'ignored'.
	customClass compile: 'stonContainSubObjects ^ true'.
	customClass compile: 'stonOn: writer writer writeObject: self named: #Array listSingleton: 42'.
	omittedHolder := customClass new.
	cyclicOmitted := #outer -> omittedHolder.
	omittedHolder instVarNamed: #ignored put: cyclicOmitted.
	self assert: (STON toString: cyclicOmitted) equals: '#outer:Array[42]'.

	"Custom stonOn: that emits a computed cyclic association without storing it in an ivar still breaks the cycle"
	customClass := Object newAnonymousSubclass.
	customClass addInstVarNamed: 'supplier'.
	customClass compile: 'stonContainSubObjects ^ true'.
	customClass compile: 'stonOn: writer writer writeObject: self named: #Array listSingleton: supplier value'.
	syntheticHolder := customClass new.
	cyclicSynthetic := #root -> syntheticHolder.
	syntheticHolder instVarNamed: #supplier put: [ cyclicSynthetic ].
	self
		assert: (STON toString: cyclicSynthetic)
		equals: 'Association{#key:#root,#value:Array[@1]}'
]
