"
SUnit tests for CairoFontFace native resource retention and finalization ordering.
"
Class {
	#name : 'CairoFontFaceTest',
	#superclass : 'TestCase',
	#category : 'Athens-Cairo-Tests-Text',
	#package : 'Athens-Cairo-Tests',
	#tag : 'Text'
}

{ #category : 'tests' }
CairoFontFaceTest >> testCairoFontFaceFinalizesBeforeFreeTypeFaceAndExternalMemory [

	| baseMemClass baseFaceClass fontAsset order memClass faceClass cairoClass buildGraph |
	baseMemClass := self class environment
		                at: #FreeTypeExternalMemory
		                ifAbsent: [ ^ self skip ].
	baseFaceClass := self class environment
		                 at: #FreeTypeFace
		                 ifAbsent: [ ^ self skip ].
	fontAsset := self class environment
		             at: #SourceSansProRegular
		             ifAbsent: [ ^ self skip ].

	order := OrderedCollection new.
	memClass := baseMemClass newAnonymousSubclass.
	memClass class addInstVarNamed: 'events'.
	memClass class
		compile: 'finalizeResourceData: data
			events add: #externalMemory.
			super finalizeResourceData: data'.
	memClass instVarNamed: 'events' put: order.

	faceClass := baseFaceClass newAnonymousSubclass.
	faceClass class addInstVarNamed: 'events'.
	faceClass class
		compile: 'finalizeResourceData: data
			events add: #ft2Face.
			super finalizeResourceData: data'.
	faceClass instVarNamed: 'events' put: order.

	cairoClass := CairoFontFace newAnonymousSubclass.
	cairoClass class addInstVarNamed: 'events'.
	cairoClass class
		compile: 'finalizeResourceData: data
			events add: #cairoFontFace.
			super finalizeResourceData: data'.
	cairoClass instVarNamed: 'events' put: order.

	buildGraph := [
		| mem face cairo |
		mem := memClass basicNew
			bytes: fontAsset fontContents;
			validate;
			yourself.
		face := faceClass basicNew
			fileContentsExternalMemory: mem;
			index: 0;
			validate;
			yourself.
		cairo := cairoClass basicNew.
		cairo setHandle: (CairoFontFace primFtFace: face getHandle loadFlags: 0) getHandle copy.
		cairo initializeWithFreetypeFace: face ].
	buildGraph value.

	6 timesRepeat: [
		SmalltalkImage current garbageCollect.
		Processor yield.
		(Delay forMilliseconds: 15) wait ].

	self assert: order asArray equals: #( #cairoFontFace #ft2Face #externalMemory )
]
