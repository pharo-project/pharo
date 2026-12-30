"
My instances implement OSWindowFormRenderer interface using SDL2 library
"
Class {
	#name : 'OSSDL2FormRenderer',
	#superclass : 'OSWindowFormRenderer',
	#instVars : [
		'texture',
		'renderer',
		'extent',
		'deferUpdates',
		'mutex'
	],
	#pools : [
		'SDL2Constants'
	],
	#category : 'OSWindow-SDL2-Rendering',
	#package : 'OSWindow-SDL2',
	#tag : 'Rendering'
}

{ #category : 'updating screen' }
OSSDL2FormRenderer >> copyAndPresentTextureRectangle: rectangle [
	| sdlRectangle |

	deferUpdates
		ifTrue: [ ^ self ].

	sdlRectangle := rectangle asSDLRect.
	renderer copy: texture srcRect: sdlRectangle dstRect: sdlRectangle.
	renderer present
]

{ #category : 'private' }
OSSDL2FormRenderer >> createRenderer [
	renderer := backendWindow sdl2Window createDefaultRenderer
]

{ #category : 'private' }
OSSDL2FormRenderer >> createTexture [
	"Existing texture released explicitly to avoid memory leak on resize (issue#11183)"
	texture ifNotNil: [ texture destroy ].
	texture := renderer createTextureFormat: SDL_PIXELFORMAT_XRGB8888
						access: SDL_TEXTUREACCESS_STREAMING width: form width height: form height.
	extent := form extent
]

{ #category : 'updating screen' }
OSSDL2FormRenderer >> deferUpdatesWhile: aBlock [
	deferUpdates := true.
	aBlock ensure: [ deferUpdates := false. ].
	self useDeferredUpdates
]

{ #category : 'deleting' }
OSSDL2FormRenderer >> destroy [
	mutex critical: [
		(texture isNil or: [ renderer isNil ])
			ifTrue: [ ^ self ].
		texture destroy.
		renderer destroy.
		texture := nil.
		renderer := nil.
	]
]

{ #category : 'initialization' }
OSSDL2FormRenderer >> initialize [
	super initialize.
	deferUpdates := false.
	mutex := Mutex new
]

{ #category : 'accessing' }
OSSDL2FormRenderer >> outputExtent [

	^ renderer outputExtent
]

{ #category : 'private' }
OSSDL2FormRenderer >> primitiveUpdateRectangle: rectangle externalForm: externalForm [

	"We need to do this ugly hack because the Mutex that is used in the renderer is not correctly liberated when there is an exception. Issue #10156. Once it is fixed, we can signal the exception as normal people."

	[externalForm copy: rectangle from: form to: rectangle origin rule: Form over]
		on:Exception do: [ :e | Stdio stdout << ('There was an error during copy, we should not throw an exception here:' , e printString); crlf; flush. ]
]

{ #category : 'updating screen' }
OSSDL2FormRenderer >> updateAll [
	mutex critical: [
		self validate
			ifFalse: [ ^ self ].

		texture updateTexturePixels: form bits pitch: form width * 4.

		deferUpdates
			ifTrue: [ ^ self ].
		renderer copy: texture.
		renderer present
	]
]

{ #category : 'updating screen' }
OSSDL2FormRenderer >> updateAreas: allDamage immediate: forceToScreen [

	| intersection updateUnion |
	mutex critical: [
		self validate ifFalse: [ ^ self ].
		updateUnion := nil.
		self withLockedExternalFormDo: [ :externalForm |
			allDamage do: [ :rectangle |
				intersection := rectangle
					intersect: (0 @ 0 corner: extent)
					ifNone: [ nil ].
				intersection ifNotNil: [
					self
						primitiveUpdateRectangle: intersection
						externalForm: externalForm.
					updateUnion := updateUnion
						ifNil: [ intersection ]
						ifNotNil: [ updateUnion merge: intersection ] ] ] ].
		updateUnion ifNotNil: [
			self copyAndPresentTextureRectangle: updateUnion ] ]
]

{ #category : 'updating screen' }
OSSDL2FormRenderer >> updateRectangle: rectangle [

	| intersection updated |
	mutex critical: [
		self validate ifFalse: [ ^ self ].
		intersection := rectangle
			intersect: (0 @ 0 corner: extent)
			ifNone: [ ^ self ].
		updated := false.
		self withLockedExternalFormDo: [ :externalForm |
			self
				primitiveUpdateRectangle: intersection
				externalForm: externalForm.
			updated := true ].
		updated ifTrue: [
			self copyAndPresentTextureRectangle: intersection ] ]
]

{ #category : 'private' }
OSSDL2FormRenderer >> useDeferredUpdates [
	mutex critical: [
		renderer
			copy: texture;
			present
	]
]

{ #category : 'private' }
OSSDL2FormRenderer >> validate [
	form ifNil: [ ^ false ].
	(renderer isNil or: [renderer isNull]) ifTrue: [ self createRenderer ].
	(texture isNil or: [texture isNull or: [ form extent ~= extent ]])
		ifTrue: [ self createTexture ].
	^ true
]

{ #category : 'private' }
OSSDL2FormRenderer >> withLockedExternalFormDo: aBlock [

	| pixels pitch lockStatus externalForm |
	pixels := ExternalAddress new.
	pitch := 0.
	lockStatus := -1.
	ExternalAddress allocate: 4 bytesDuring: [ :pitchHolder |
		lockStatus := texture lockPixels: pixels pitch: pitchHolder.
		pitch := pitchHolder signedLongAt: 1 ].
	(lockStatus = 0 and: [ pixels isNull not ]) ifFalse: [ ^ self ].

	externalForm := nil.
	[
		externalForm := OSSDL2ExternalForm
			extent: extent
			depth: 32
			pitch: pitch
			bits: pixels.
		aBlock value: externalForm ]
		ensure: [
			texture unlock.
			externalForm ifNotNil: [ externalForm destroySurface ] ]
]
