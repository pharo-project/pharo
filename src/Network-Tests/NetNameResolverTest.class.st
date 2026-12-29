"
SUnit tests for NetNameResolver 
"
Class {
	#name : 'NetNameResolverTest',
	#superclass : 'TestCase',
	#category : 'Network-Tests-Kernel',
	#package : 'Network-Tests',
	#tag : 'Kernel'
}

{ #category : 'accessing' }
NetNameResolverTest >> localHostAddressIsLoopBackAddress [
		^NetNameResolver localHostAddress = NetNameResolver loopBackAddress
]

{ #category : 'accessing' }
NetNameResolverTest >> localHostNameIsLoopBackName [
		^NetNameResolver localHostName = NetNameResolver loopBackName
]

{ #category : 'tests' }
NetNameResolverTest >> testAddressFromStringRejectsHostnamesWithIPv4Prefix [

	self assert: (NetNameResolver addressFromString: '1.2.3.4.example.com') isNil.
	self assert: (NetNameResolver addressFromString: '127.0.0.1.nip.io') isNil.
	self assert: (NetNameResolver addressFromString: '1.2.3.4.5') isNil.
	self assert: (NetNameResolver addressFromString: '1.2.3.4/24') isNil.
	self assert: (NetNameResolver addressFromString: '1.2.3.4abc') isNil.
	self assert: (NetNameResolver addressFromString: '256.0.0.1') isNil.
	self assert: (NetNameResolver addressFromString: '010.0.0.1') isNil.
	self assert: (NetNameResolver addressFromString: (String with: 16r0661 asCharacter) , '.2.3.4') isNil.
	self assert: (NetNameResolver addressFromString: '1.2.3') isNil.
	self assert: (NetNameResolver addressFromString: '') isNil
]

{ #category : 'tests' }
NetNameResolverTest >> testAddressFromStringRejectsMalformedColonStrings [

	self assert: (NetNameResolver addressFromString: 'example.com:8080') isNil.
	self assert: (NetNameResolver addressFromString: '127.0.0.1:8080') isNil
]

{ #category : 'tests' }
NetNameResolverTest >> testAddressFromStringValidIPv4 [

	self assert: (NetNameResolver addressFromString: '1.2.3.4') equals: #[ 1 2 3 4 ].
	self assert: (NetNameResolver addressFromString: '1,2,3,4') equals: #[ 1 2 3 4 ].
	self assert: (NetNameResolver addressFromString: '1 2 3 4') equals: #[ 1 2 3 4 ].
	self assert: (NetNameResolver addressFromString: ' 127.0.0.1 ') equals: #[ 127 0 0 1 ].
	self assert: (NetNameResolver addressFromString: '0.0.0.0') equals: #[ 0 0 0 0 ].
	self assert: (NetNameResolver addressFromString: '255.255.255.255') equals: #[ 255 255 255 255 ]
]

{ #category : 'tests' }
NetNameResolverTest >> testConcurrentInitializeNetworkIsSerialized [

	| probe initCount primCalls initialized start done errors |
	initCount := 0.
	primCalls := 0.
	initialized := false.
	errors := SharedQueue new.
	start := Semaphore new.
	done := Semaphore new.
	probe := NetNameResolver newAnonymousSubclass.
	probe class addInstVarNamed: 'initializedFlag'.
	probe class addInstVarNamed: 'primCallCount'.
	probe class addInstVarNamed: 'localSemaphore'.
	probe class addInstVarNamed: 'localMutex'.
	probe class
		compile: 'isInitialized ^ initializedFlag == true';
		compile: 'primCallCount ^ primCallCount ifNil: [ 0 ]';
		compile: 'resolverMutex ^ localMutex ifNil: [ localMutex := Mutex new ]';
		compile: 'resolverSemaphore ^ localSemaphore';
		compile: 'resolverSemaphore: aSema localSemaphore := aSema';
		compile: 'resolverStatus ^ self isInitialized ifTrue: [ 1 ] ifFalse: [ 0 ]';
		compile: 'primInitializeNetwork: idx
			primCallCount := self primCallCount + 1.
			(Delay forMilliseconds: 15) wait.
			initializedFlag := true.
			^ self'.
	[
		1 to: 8 do: [ :i |
			[
				start wait.
				[
					probe initializeNetwork.
					initCount := initCount + 1 ]
					on: Error
					do: [ :ex | errors nextPut: ex ].
				done signal ] fork ].
		8 timesRepeat: [ start signal ].
		8 timesRepeat: [ done wait ].
		initialized := probe isInitialized.
		primCalls := probe instVarNamed: 'primCallCount' ]
		ensure: [
			probe resolverSemaphore ifNotNil: [ :s |
				ExternalSemaphoreTable unregisterExternalObject: s.
				probe resolverSemaphore: nil ] ].
	self assert: errors isEmpty.
	self assert: initialized.
	self assert: primCalls equals: 1.
	self assert: initCount equals: 8
]

{ #category : 'tests' }
NetNameResolverTest >> testFailedInitializeNetworkSignalsOutsideMutexAndCleansUp [

	| probe mutexUnlocked |
	probe := NetNameResolver newAnonymousSubclass.
	probe class addInstVarNamed: 'localSemaphore'.
	probe class addInstVarNamed: 'localMutex'.
	probe class
		compile: 'resolverMutex ^ localMutex ifNil: [ localMutex := Mutex new ]';
		compile: 'resolverSemaphore ^ localSemaphore';
		compile: 'resolverSemaphore: aSema localSemaphore := aSema';
		compile: 'resolverStatus ^ 0';
		compile: 'primInitializeNetwork: idx ^ nil'.
	mutexUnlocked := false.
	[
		[ probe initializeNetwork ]
			on: NoNetworkError
			do: [ :ex |
				| checker |
				checker := [
					probe resolverMutex critical: [ mutexUnlocked := true ] ] fork.
				(Delay forMilliseconds: 10) wait.
				checker terminate ] ]
		ensure: [
			probe resolverSemaphore ifNotNil: [ :s |
				ExternalSemaphoreTable unregisterExternalObject: s.
				probe resolverSemaphore: nil ] ].
	self assert: mutexUnlocked.
	self assert: probe resolverSemaphore isNil
]

{ #category : 'tests' }
NetNameResolverTest >> testLocalHostAddress [
	self skip. "This test is currently broken"
	NetNameResolver isConnected
		ifTrue: [self deny: self localHostAddressIsLoopBackAddress]
		ifFalse: [self assert: self localHostAddressIsLoopBackAddress]
]

{ #category : 'tests' }
NetNameResolverTest >> testLocalHostName [
	self deny: NetNameResolver localHostName isNil.
	NetNameResolver isConnected
		ifTrue: [self deny: self localHostNameIsLoopBackName]
		ifFalse: [self assert: self localHostNameIsLoopBackName]
]
