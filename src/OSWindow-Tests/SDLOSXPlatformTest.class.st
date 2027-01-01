Class {
	#name : 'SDLOSXPlatformTest',
	#superclass : 'TestCase',
	#category : 'OSWindow-Tests',
	#package : 'OSWindow-Tests'
}

{ #category : 'tests' }
SDLOSXPlatformTest >> testInitPlatformSpecificSkipsAppKitSetupInWorkerThread [

	| platformSubclass platform |
	platformSubclass := SDLOSXPlatform newAnonymousSubclass.
	platformSubclass compile: 'isRunningInWorkerThread ^ true'.
	platform := platformSubclass new.

	"In worker mode on macOS, same-thread AppKit calls (finishLaunching / installInOSXWindow)
	 deadlock waiting for the main thread. Returning early must avoid touching ObjCLibrary."
	self shouldnt: [ platform initPlatformSpecific ] raise: Error
]

{ #category : 'tests' }
SDLOSXPlatformTest >> testIsRunningInWorkerThreadDelegatesToVM [

	self
		assert: SDLOSXPlatform new isRunningInWorkerThread
		equals: Smalltalk vm isRunningInWorkerThread
]
