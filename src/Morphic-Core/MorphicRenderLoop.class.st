"
I run cycles of a Morphic world: each cycle processes the world's input events, runs its deferred messages, steps and alarms, and draws it. I cycle the extra worlds of native windows too.

I cycle the world I was created on (`MorphicRenderLoop on: aWorld`), or the main world, `World`, by default.

## Design Rationale

- I hold my world instead of asking a global for it. The global `ActiveWorld` changes from other processes: a test typing through the hand of its own world makes that world active. A loop that cycled the active world ran that test world from the UI process, while the test ran it too.
- `ActiveWorld` is still one global shared by every process. Making it local to each process is the remaining fix.

## Life cycle

1. `MorphicUIManager>>spawnNewProcess` creates the loop of the Morphic UI process, on the main world, and runs it forever with `doOneCycleWhile:`.
2. `MenuMorph>>invokeAt:in:allowKeyboard:` and `HandMorph>>captureEventsUntil:` create a loop on their world and run it until the menu closes or the capture ends.
3. `AndreasSystemProfiler class>>spyOnWorldFor:` and `AbstractIceGitCommandLineAction>>executeUsingWindowsSubProcess:arguments:workingDirectory:onExit:` create a loop on the main world to keep the UI alive while they wait.
"
Class {
	#name : 'MorphicRenderLoop',
	#superclass : 'Object',
	#instVars : [
		'world'
	],
	#category : 'Morphic-Core-Kernel',
	#package : 'Morphic-Core',
	#tag : 'Kernel'
}

{ #category : 'instance creation' }
MorphicRenderLoop class >> new [

	^ self on: World
]

{ #category : 'instance creation' }
MorphicRenderLoop class >> on: aWorld [

	^ self basicNew initializeOn: aWorld
]

{ #category : 'deferred message' }
MorphicRenderLoop >> defer: aValuable [

	world defer: aValuable
]

{ #category : 'initialization' }
MorphicRenderLoop >> doOneCycle [
	"Cycle the extra worlds, then my world. I never cycle the active world: another process can make its own world active"

	WorldState doDrawCycleWith: [
		| extraWorlds |
		extraWorlds := WorldMorph extraWorlds.
		extraWorlds do: [ :each | each doOneCycle ].
		(extraWorlds includes: world) ifFalse: [ world doOneCycle ] ]
]

{ #category : 'initialization' }
MorphicRenderLoop >> doOneCycleWhile: aBlock [

	[ aBlock value ] whileTrue: [
		self doOneCycle.
		"Collaborate with other processes in the same priority"
		Processor yield. ]
]

{ #category : 'initialization' }
MorphicRenderLoop >> initializeOn: aWorld [

	self initialize.
	world := aWorld
]
