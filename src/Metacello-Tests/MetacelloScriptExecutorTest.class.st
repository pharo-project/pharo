"
I check how a script of Metacello image or Metacello registry treats the baseline it names.
"
Class {
	#name : 'MetacelloScriptExecutorTest',
	#superclass : 'MetacelloTestCase',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testARegistryActionAnswersOneEntryPerRoot [

	| specs |
	specs := Metacello new
		         baseline: 'TestToLock2';
		         repository: 'http://repo.com';
		         baseline: 'TestToLock1' repository: 'http://repo.com';
		         register.

	self assert: (specs collect: [ :each | each name ]) equals: #( 'TestToLock2' 'TestToLock1' ).
	self
		assertCollection: (MetacelloProjectRegistry projects collect: [ :each | each name ])
		includesAll: #( 'TestToLock1' 'TestToLock2' )
]

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testARegistryScriptOnABaselineNotRegisteredIsAnError [

	self
		should: [
				Metacello registry
					baseline: 'TestNotRegistered';
					lock ]
		raise: NotFound
]

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testARegistryScriptOnARegisteredBaselineAnswersItsSpec [

	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://repo.com';
		register.

	self
		assert: ((Metacello registry
				  baseline: 'TestToLock2';
				  list) collect: [ :each | each name ])
		equals: #( 'TestToLock2' )
]

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testAScriptInAnotherProcessWaitsForTheOneRunning [
	"A script runs on a copy of the registry that it installs, and puts back the registry it found unless it keeps its copy. A resolve that started while a load ran, and ended after it, put back the registry from before the load, losing what the load registered"

	| loadPaused letLoadGo resolvePaused letResolveGo loadDone resolveDone errors |
	loadPaused := Semaphore new.
	letLoadGo := Semaphore new.
	resolvePaused := Semaphore new.
	letResolveGo := Semaphore new.
	loadDone := Semaphore new.
	resolveDone := Semaphore new.
	errors := OrderedCollection new.
	[
		[
			Metacello new
				baseline: 'TestToLock1';
				repository: 'http://repo.com';
				loader: MetacelloTestLoader new;
				resolver: (MetacelloPausingResolver signalling: loadPaused waitingFor: letLoadGo);
				load ]
			on: Error
			do: [ :error | errors add: error ].
		loadDone signal ] fork.
	loadPaused wait.
	[
		[
			Metacello new
				baseline: 'TestNoHooks';
				repository: 'http://repo.com';
				resolver: (MetacelloPausingResolver signalling: resolvePaused waitingFor: letResolveGo);
				resolve ]
			on: Error
			do: [ :error | errors add: error ].
		resolveDone signal ] fork.
	resolvePaused waitTimeoutMilliseconds: 200.
	letLoadGo signal.
	loadDone wait.
	letResolveGo signal.
	resolveDone wait.

	self assertEmpty: errors.
	self assert:
		(MetacelloProjectRegistry registrationNamed: 'TestToLock1' ifPresent: [ :each | each loadedInImage ] ifAbsent: [ false ])
]

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testAScriptWhileAnotherIsStoppedInADebuggerIsAnError [
	"A script stopped in a debugger would keep the others waiting until the debugger is closed: run from the UI process, one would freeze the image"

	| held process |
	held := Semaphore new.
	process := [
		           MetacelloScriptExecutor critical: [
			           held signal.
			           Processor activeProcess suspend ] ] fork.
	held wait.
	[
		self
			should: [
				Metacello new
					baseline: 'TestToLock2';
					repository: 'http://repo.com';
					register ]
			raise: MetacelloError ] ensure: [ process terminate ]
]

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testAScriptWithoutRootIsAnError [

	self
		should: [ Metacello new load ]
		raise: MetacelloNoRootError
		with: [ :error | self assert: error messageText equals: 'The script names no baseline' ]
]

{ #category : 'tests' }
MetacelloScriptExecutorTest >> testAnImageScriptOnABaselineNotLoadedIsAnError [

	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://repo.com';
		register.

	self
		should: [
				Metacello image
					baseline: 'TestToLock2';
					lock ]
		raise: NotFound
]
