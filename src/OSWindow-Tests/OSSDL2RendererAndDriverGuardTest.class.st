"
Unit tests for OSSDL2FormRenderer damage clipping, pitch propagation, and lock failure guards, as well as OSSDL2Driver WindowMap locking and windowless file drop handling.
"
Class {
	#name : 'OSSDL2RendererAndDriverGuardTest',
	#superclass : 'TestCase',
	#category : 'OSWindow-Tests-Events',
	#package : 'OSWindow-Tests',
	#tag : 'Events'
}

{ #category : 'tests' }
OSSDL2RendererAndDriverGuardTest >> testDriverWindowMapLockingAndWindowlessDrop [
	| driver mutexBefore mockWindow nullDrop |
	driver := OSSDL2Driver basicNew.
	driver instVarNamed: #globalListeners put: WeakSet new.
	driver initializeWindowMap.
	mutexBefore := OSSDL2Driver classVarNamed: #WindowMapMutex.
	driver initializeWindowMap.
	self assert: (OSSDL2Driver classVarNamed: #WindowMapMutex) identicalTo: mutexBefore.

	mockWindow := (Object newAnonymousSubclass
		compile: 'sdl2Window ^ (Object newAnonymousSubclass compile: ''windowID ^ 987654''; yourself) new';
		yourself) new.
	mutexBefore critical: [ driver registerWindow: mockWindow ].
	self assert: (OSSDL2Driver allWindows includes: mockWindow).
	driver unregisterWindowWithId: 987654.
	self deny: (OSSDL2Driver allWindows includes: mockWindow).

	nullDrop := SDL_DropEvent new.
	nullDrop windowID: 0.
	self shouldnt: [ driver dispatchEvent: nullDrop ] raise: MessageNotUnderstood
]

{ #category : 'tests' }
OSSDL2RendererAndDriverGuardTest >> testFormRendererClipsDamageAndHonorsLockFailure [
	| rendererClass renderer copiedRects presentedRects events unlocked pixelBuffer failingTexture workingTexture |
	copiedRects := OrderedCollection new.
	presentedRects := OrderedCollection new.
	events := OrderedCollection new.
	unlocked := 0.

	rendererClass := OSSDL2FormRenderer newAnonymousSubclass.
	rendererClass addInstVarNamed: 'copied'.
	rendererClass addInstVarNamed: 'presented'.
	rendererClass addInstVarNamed: 'events'.
	rendererClass compile: 'validate ^ true'.
	rendererClass compile: 'primitiveUpdateRectangle: rect externalForm: extForm
		events add: #draw.
		copied add: rect'.
	rendererClass compile: 'copyAndPresentTextureRectangle: rect
		events add: #present.
		presented add: rect'.

	renderer := rendererClass basicNew initialize.
	renderer instVarNamed: #copied put: copiedRects.
	renderer instVarNamed: #presented put: presentedRects.
	renderer instVarNamed: #events put: events.
	renderer instVarNamed: #extent put: 100 @ 80.
	renderer instVarNamed: #form put: (Form extent: 100 @ 80 depth: 32).
	renderer instVarNamed: #backendWindow put: ((Object newAnonymousSubclass
		compile: 'extent ^ 200 @ 200';
		yourself) new).

	failingTexture := (Object newAnonymousSubclass
		compile: 'lockPixels: pixels pitch: pitchHolder ^ -1';
		compile: 'unlock self error: ''should not unlock failed lock''';
		yourself) new.
	renderer instVarNamed: #texture put: failingTexture.
	renderer updateAreas: { -10 @ -10 corner: 50 @ 50 } immediate: true.
	renderer updateRectangle: (-10 @ -10 corner: 150 @ 150).
	self assertEmpty: copiedRects.
	self assertEmpty: presentedRects.
	self assertEmpty: events.

	pixelBuffer := ExternalAddress allocate: 512 * 80.
	[
		workingTexture := (Object newAnonymousSubclass
			addInstVarNamed: 'buf';
			addInstVarNamed: 'onLock';
			addInstVarNamed: 'onUnlock';
			compile: 'lockPixels: pixels pitch: pitchHolder
				onLock value.
				pixels adoptAddress: buf.
				pitchHolder signedLongAt: 1 put: 512.
				^ 0';
			compile: 'unlock onUnlock value';
			yourself) new.
		workingTexture instVarNamed: #buf put: pixelBuffer.
		workingTexture instVarNamed: #onLock put: [ events add: #lock ].
		workingTexture instVarNamed: #onUnlock put: [
			events add: #unlock.
			unlocked := unlocked + 1 ].
		renderer instVarNamed: #texture put: workingTexture.

		renderer updateAreas: { -20 @ -10 corner: 140 @ 50 } immediate: true.
		self assert: copiedRects size equals: 1.
		self assert: copiedRects first equals: (0 @ 0 corner: 100 @ 50).
		self assert: presentedRects first equals: (0 @ 0 corner: 100 @ 50).
		self assert: unlocked equals: 1.
		self assert: events asArray equals: #( #lock #draw #unlock #present ).

		copiedRects removeAll.
		presentedRects removeAll.
		events removeAll.
		renderer updateRectangle: (10 @ 10 corner: 160 @ 160).
		self assert: copiedRects first equals: (10 @ 10 corner: 100 @ 80).
		self assert: presentedRects first equals: (10 @ 10 corner: 100 @ 80).
		self assert: unlocked equals: 2.
		self assert: events asArray equals: #( #lock #draw #unlock #present ) ]
		ensure: [ pixelBuffer free ]
]
