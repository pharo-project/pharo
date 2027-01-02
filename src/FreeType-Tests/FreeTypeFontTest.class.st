Class {
	#name : 'FreeTypeFontTest',
	#superclass : 'TestCase',
	#category : 'FreeType-Tests-Fonts',
	#package : 'FreeType-Tests',
	#tag : 'Fonts'
}

{ #category : 'tests' }
FreeTypeFontTest >> testANewFontIsCachedOnlyWithItsFace [
	"Another process can search the font cache while this one makes a font. It must not find the new font there before the font has its face."

	| font |
	"Faces are shared, so without this the test could get a font that an earlier run made."
	FreeTypeTestFont all removeAll.
	font := FreeTypeTestFont fromBytes: SourceSansProRegular fontContents pointSize: 30.
	self deny: font cachedBeforeItsFace.
	self assert: (FreeTypeTestFont all includes: font)
]

{ #category : 'tests' }
FreeTypeFontTest >> testFreeTypeFaceCopyPreservesOriginalHandle [

	| unvalidated unvalidatedCopy original originalAddress copy |
	unvalidated := FreeTypeFace basicNew
		fileContentsExternalMemory: (FreeTypeExternalMemory bytes: SourceSansProRegular fontContents);
		index: 0;
		yourself.
	unvalidatedCopy := unvalidated copy.
	self assert: unvalidatedCopy isValid.

	original := FreeTypeFace basicNew
		fileContentsExternalMemory: (FreeTypeExternalMemory bytes: SourceSansProRegular fontContents);
		index: 0;
		validate;
		yourself.
	self assert: original isValid.
	originalAddress := original getHandle asInteger.
	self deny: originalAddress equals: 0.

	copy := original copy.
	self assert: original isValid.
	self assert: original getHandle asInteger equals: originalAddress.
	self assert: copy isValid.
	self deny: copy getHandle identicalTo: original getHandle.
	self deny: copy getHandle asInteger equals: originalAddress
]

{ #category : 'tests' }
FreeTypeFontTest >> testFreeTypeFaceFinalizesBeforeExternalMemory [

	| order memClass faceClass keepAlive buildGraph |
	order := OrderedCollection new.
	memClass := FreeTypeExternalMemory newAnonymousSubclass.
	memClass class addInstVarNamed: 'events'.
	memClass class
		compile: 'finalizeResourceData: data
			events add: #externalMemory.
			super finalizeResourceData: data'.
	memClass instVarNamed: 'events' put: order.

	faceClass := FreeTypeFace newAnonymousSubclass.
	faceClass class addInstVarNamed: 'events'.
	faceClass class
		compile: 'finalizeResourceData: data
			events add: #ft2Face.
			super finalizeResourceData: data'.
	faceClass instVarNamed: 'events' put: order.

	keepAlive := Array new: 1.
	buildGraph := [
		| mem face1 |
		mem := memClass basicNew
			bytes: SourceSansProRegular fontContents;
			validate;
			yourself.
		face1 := faceClass basicNew
			fileContentsExternalMemory: mem;
			index: 0;
			validate;
			yourself.
		keepAlive at: 1 put: face1 copy ].
	buildGraph value.

	4 timesRepeat: [
		SmalltalkImage current garbageCollect.
		Processor yield.
		(Delay forMilliseconds: 15) wait ].

	self assert: order asArray equals: #( #ft2Face ).
	self assert: keepAlive first isValid.

	keepAlive at: 1 put: nil.

	6 timesRepeat: [
		SmalltalkImage current garbageCollect.
		Processor yield.
		(Delay forMilliseconds: 15) wait ].

	self assert: order asArray equals: #( #ft2Face #ft2Face #externalMemory )
]

{ #category : 'tests' }
FreeTypeFontTest >> testPrimCopyToExternalMemoryPreservesPinState [

	| pinnedBytes unpinnedBytes mem1 mem2 |
	unpinnedBytes := #[ 10 20 30 40 ].
	self deny: unpinnedBytes isPinnedInMemory.
	mem1 := FreeTypeExternalMemory bytes: unpinnedBytes.
	mem1 validate.
	self assert: mem1 isValid.
	self deny: unpinnedBytes isPinnedInMemory.

	pinnedBytes := #[ 50 60 70 80 ] copy.
	pinnedBytes pinInMemory.
	self assert: pinnedBytes isPinnedInMemory.
	[
		mem2 := FreeTypeExternalMemory bytes: pinnedBytes.
		mem2 validate.
		self assert: mem2 isValid.
		self assert: pinnedBytes isPinnedInMemory ]
		ensure: [ pinnedBytes unpinInMemory ]
]

{ #category : 'tests' }
FreeTypeFontTest >> testReleaseCachedState [

	| font glyphBlock glyphFormXScale1 glyphFormYScale1 glyphFormXScale2 |

	font := FreeTypeFont fromBytes: SourceSansProRegular fontContents pointSize: 30.
	glyphBlock := [ :character :scale |
		font glyphOf: character colorValue: (Color black pixelValueForDepth: 32)
			mono: false subpixelPosition: 0 scale: scale ].
	glyphFormXScale1 := glyphBlock value: $X value: 1.
	glyphFormYScale1 := glyphBlock value: $Y value: 1.
	glyphFormXScale2 := glyphBlock value: $X value: 2.
	self assert: (glyphBlock value: $X value: 1) identicalTo: glyphFormXScale1.
	self assert: (glyphBlock value: $Y value: 1) identicalTo: glyphFormYScale1.
	self assert: (glyphBlock value: $X value: 2) identicalTo: glyphFormXScale2.
	font releaseCachedState.
	self deny: (glyphBlock value: $X value: 1) identicalTo: glyphFormXScale1.
	self deny: (glyphBlock value: $Y value: 1) identicalTo: glyphFormYScale1.
	self deny: (glyphBlock value: $X value: 2) identicalTo: glyphFormXScale2.
]
