Class {
	#name : 'FastStepThroughTest',
	#superclass : 'StepThroughTest',
	#category : 'Debugger-Model-Tests-Core',
	#package : 'Debugger-Model-Tests',
	#tag : 'Core'
}

{ #category : 'testing' }
FastStepThroughTest class >> shouldInheritSelectors [

	^ true
]

{ #category : 'utilities' }
FastStepThroughTest >> settingUpSessionAndProcessAndContextForBlock: block [

	super settingUpSessionAndProcessAndContextForBlock: block.
	currentFastStepThrough := DebugSession fastStepThroughMode.
	DebugSession fastStepThroughMode: true.
	session := DebugSession named: 'test session' on: process startedAt: context
]

{ #category : 'tests' }
FastStepThroughTest >> testStepThroughEnsureWithCleanBlock [

	| log stops steps |
	log := OrderedCollection new.
	self settingUpSessionAndProcessAndContextForBlock: [
		[ #(1 2) collect: [ :x | x squared ] ] ensure: [ log add: #done ] ].
	stops := OrderedCollection new.
	steps := 0.
	[ session interruptedProcess isTerminated not and: [ steps < 60 ] ] whileTrue: [
		| ctx node |
		ctx := session interruptedContext.
		node := ctx method sourceNodeForPC: ctx pc.
		(node isMessage and: [ #(squared add:) includes: node selector ]) ifTrue: [
			stops add: node selector ].
		session stepThrough.
		steps := steps + 1 ].

	self assert: (stops includes: #squared).
	self assert: log asArray equals: #( done )
]


{ #category : 'helpers' }
FastStepThroughTest >> signalWarningForStepThrough [

	^ Warning signal: 'a'
]

{ #category : 'tests' }
FastStepThroughTest >> testStepThroughWarningHandlerInProtectedBlock [

	| log stops steps |
	log := OrderedCollection new.
	self settingUpSessionAndProcessAndContextForBlock: [
		[ log add: self signalWarningForStepThrough ]
			on: Warning
			do: [ :e |
				log add: #handled.
				e resume: 5 ] ].
	stops := OrderedCollection new.
	steps := 0.
	[ session interruptedProcess isTerminated not and: [ steps < 60 ] ] whileTrue: [
		| ctx node |
		ctx := session interruptedContext.
		node := ctx method sourceNodeForPC: ctx pc.
		node isMessage ifTrue: [ stops add: node selector ].
		session stepThrough.
		steps := steps + 1 ].

	self assert: log asArray equals: #( handled 5 ).
	self assert: (stops includes: #signalWarningForStepThrough)
]

{ #category : 'tests' }
FastStepThroughTest >> testStepThroughCullBlockInAtIfPresent [

	| dict result stops steps |
	dict := Dictionary newFromPairs: #( a 41 ).
	result := nil.
	self settingUpSessionAndProcessAndContextForBlock: [
		dict at: #a ifPresent: [ :v | result := v + 1 ] ].
	stops := OrderedCollection new.
	steps := 0.
	[ session interruptedProcess isTerminated not and: [ steps < 40 ] ] whileTrue: [
		| ctx node |
		ctx := session interruptedContext.
		node := ctx method sourceNodeForPC: ctx pc.
		node isMessage ifTrue: [ stops add: node selector ].
		session stepThrough.
		steps := steps + 1 ].

	self assert: result equals: 42.
	self assert: (stops includes: #+)
]
