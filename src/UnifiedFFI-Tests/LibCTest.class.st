"
SUnit tests for LibC pipe, stream, and null-pointer safety contracts.
"
Class {
	#name : 'LibCTest',
	#superclass : 'TestCase',
	#category : 'UnifiedFFI-Tests-Libraries',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Libraries'
}

{ #category : 'tests' }
LibCTest >> testFgetcAndPipeCloseReturnIntegers [

	| pipe firstByte secondByte closeStatus |
	OSPlatform current isWindows ifTrue: [ ^ self skip ].
	pipe := LibC uniqueInstance pipe: 'printf A' mode: 'r'.
	self deny: pipe isNull.
	[
		firstByte := LibC uniqueInstance fgetc: pipe.
		secondByte := LibC uniqueInstance fgetc: pipe ]
		ensure: [ closeStatus := LibC uniqueInstance pipeClose: pipe ].
	self assert: firstByte isInteger.
	self assert: firstByte equals: $A asciiValue.
	self assert: secondByte isInteger.
	self assert: secondByte equals: -1.
	self assert: closeStatus isInteger.
	self assert: closeStatus equals: 0
]

{ #category : 'tests' }
LibCTest >> testNullStreamGuardsPreventSegfault [

	| probeClass |
	OSPlatform current isWindows ifFalse: [
		| pipe |
		pipe := LibC uniqueInstance pipe: 'true' mode: 'r'.
		pipe isNull ifFalse: [
			[ LibC uniqueInstance fgetc: pipe ]
				ensure: [ LibC uniqueInstance pipeClose: pipe ] ] ].

	2 timesRepeat: [
		self
			should: [ LibC uniqueInstance fgetc: ExternalAddress null ]
			raise: Error
			whoseDescriptionIncludes: 'Cannot read from NULL stream'
			description: 'Null stream fgetc: must raise explicit error'.
		self
			should: [ LibC uniqueInstance pipeClose: ExternalAddress null ]
			raise: Error
			whoseDescriptionIncludes: 'Cannot close NULL stream'
			description: 'Null stream pipeClose: must raise explicit error' ].

	probeClass := LibC newAnonymousSubclass.
	probeClass compile: 'pipe: command mode: mode ^ ExternalAddress null'.
	self
		should: [ probeClass basicNew resultOfCommand: 'ignored' ]
		raise: Error
		whoseDescriptionIncludes: 'Failed to open command pipe'
		description: 'Null popen return must raise pipe error'
]

{ #category : 'tests' }
LibCTest >> testResultOfCommandReadsOutput [

	OSPlatform current isWindows ifTrue: [ ^ self skip ].
	self
		assert: (LibC resultOfCommand: 'printf "hello-pharo"')
		equals: 'hello-pharo'
]
