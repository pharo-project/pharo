Class {
	#name : 'FastStepThroughTest',
	#superclass : 'StepThroughTest',
	#category : 'Debugger-Model-Tests-Core',
	#package : 'Debugger-Model-Tests',
	#tag : 'Core'
}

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
