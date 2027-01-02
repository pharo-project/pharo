"
A ProcessSpecificTest is a test case for process local and dynamic variables.

"
Class {
	#name : 'ProcessSpecificTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Tests-Processes',
	#package : 'Kernel-Tests',
	#tag : 'Processes'
}

{ #category : 'testing' }
ProcessSpecificTest >> checkDynamic: value [
	self assert: TestDynamicVariable value equals: value
]

{ #category : 'testing' }
ProcessSpecificTest >> checkLocal: value [
	self assert: TestLocalVariable value equals: value
]

{ #category : 'tests' }
ProcessSpecificTest >> testDynamicVariable [

	| s1 s2 p1ToP2 p2ToP1 p1stopped p2stopped p1 p2 |
	self timeLimit: 20 seconds.
	s1 := Semaphore new.
	s2 := Semaphore new.
	p1ToP2 := Semaphore new.
	p2ToP1 := Semaphore new.
	p1stopped := p2stopped := false.
	p1 := [
		[
			TestDynamicVariable value: 1 during: [
				self checkDynamic: 1.
				p1ToP2 signal.
				self deny: (p2ToP1 waitTimeoutSeconds: 5).
				self checkDynamic: 1.
				TestDynamicVariable value: 3 during: [
					p1ToP2 signal.
					self deny: (p2ToP1 waitTimeoutSeconds: 5).
					self checkDynamic: 3 ].
				self checkDynamic: 1 ].
			self checkDynamic: nil.
			p1stopped := true ] ensure: [
			p1ToP2 signal.
			s1 signal ] ] fork.

	p2 := [
		[
			TestDynamicVariable value: 2 during: [
				self checkDynamic: 2.
				self deny: (p1ToP2 waitTimeoutSeconds: 5).
				p2ToP1 signal.
				self checkDynamic: 2.
				self deny: (p1ToP2 waitTimeoutSeconds: 5).
				self checkDynamic: 2.
				p2ToP1 signal ].
			self checkDynamic: nil.
			p2stopped := true ] ensure: [
			p2ToP1 signal.
			s2 signal ] ] fork.

	"Use bounded wait timeouts (10s combined, well below the 20s time limit)
	 so that if a forked process is suspended on failure instead of unwinding,
	 the test finishes promptly instead of hitting TestTookTooMuchTime."
	[
		self deny: (s1 waitTimeoutSeconds: 5).
		self deny: (s2 waitTimeoutSeconds: 5) ] ensure: [
		p1 terminate.
		p2 terminate ].
	self assert: p1stopped.
	self assert: p2stopped
]

{ #category : 'tests' }
ProcessSpecificTest >> testDynamicVariableAccessFromDifferentProcess [
	| process ready sem result |
	ready := Semaphore new.
	sem := Semaphore new.
	process := [
		TestDynamicVariable value: 123 during: [
			ready signal.
			sem wait ] ] fork.
	[
		self deny: (ready waitTimeoutSeconds: 2).
		Processor activeProcess evaluate: [ result := TestDynamicVariable value ] onBehalfOf: process ] ensure: [
		sem signal.
		process terminate ].
	self assert: result equals: 123
]

{ #category : 'tests' }
ProcessSpecificTest >> testDynamicVariableBlockReturnValue [
	| returnValue |
	returnValue := TestDynamicVariable value: 10 during: [ TestDynamicVariable value + 1 ].
	self assert: returnValue equals: 11
]

{ #category : 'tests' }
ProcessSpecificTest >> testDynamicVariableRemovedAfterUse [
	TestDynamicVariable
		value: 3
		during: [  ].

	self assert: (Processor activeProcess psValueAt: TestDynamicVariable soleInstance index) equals: nil
]

{ #category : 'tests' }
ProcessSpecificTest >> testExecutionEnvironment [

	| newEnv |
	newEnv := ExecutionEnvironmentStub new.
	newEnv beActiveDuring: [
		self assert: CurrentExecutionEnvironment value equals: newEnv.

		DefaultExecutionEnvironment beActiveDuring: [
			self assert: CurrentExecutionEnvironment value equals: DefaultExecutionEnvironment instance].

		self assert: CurrentExecutionEnvironment value equals: newEnv.
	]
]

{ #category : 'tests' }
ProcessSpecificTest >> testInheritableVariable [

	| s1 s2 parentVar childVar |
	s1 := Semaphore new.
	s2 := Semaphore new.
	TestInheritableVariable enable.

	[ TestInheritableVariable value: #inheritedVar.
		parentVar := TestInheritableVariable value.
		[ childVar := TestInheritableVariable value. s2 signal ] fork.
		s1 signal.
	 ] fork.

	s1 waitTimeoutSeconds: 2.
	s2 waitTimeoutSeconds: 2.
	TestInheritableVariable disable.

	self assert: parentVar equals: #inheritedVar.
	self assert: childVar equals: #inheritedVar
]

{ #category : 'tests' }
ProcessSpecificTest >> testInheritingExecutionEnvironment [

	| newEnv p |
	newEnv := ExecutionEnvironmentStub new.
	newEnv beActiveDuring: [
		p := [self assert: CurrentExecutionEnvironment value equals: newEnv] fork.
	].

	self assert: newEnv forkedProcesses anyOne equals: p
]

{ #category : 'tests' }
ProcessSpecificTest >> testLocalVariable [

	| s1 s2 p1ToP2 p2ToP1 p1stopped p2stopped p1 p2 |
	s1 := Semaphore new.
	s2 := Semaphore new.
	p1ToP2 := Semaphore new.
	p2ToP1 := Semaphore new.
	p1stopped := p2stopped := false.
	p1 := [
		[
			self checkLocal: 0.
			TestLocalVariable value: 1.
			self checkLocal: 1.
			p1ToP2 signal.
			self deny: (p2ToP1 waitTimeoutSeconds: 2).
			self checkLocal: 1.
			TestLocalVariable value: 2.
			self checkLocal: 2.
			p1ToP2 signal.
			p1stopped := true ] ensure: [
			p1ToP2 signal.
			s1 signal ] ] fork.

	p2 := [
		[
			self deny: (p1ToP2 waitTimeoutSeconds: 2).
			self checkLocal: 0.
			TestLocalVariable value: 3.
			self checkLocal: 3.
			p2ToP1 signal.
			self deny: (p1ToP2 waitTimeoutSeconds: 2).
			self checkLocal: 3.
			TestLocalVariable value: 4.
			self checkLocal: 4.
			p2stopped := true ] ensure: [
			p2ToP1 signal.
			s2 signal ] ] fork.

	"Use short wait timeouts (4s combined, well below SUnit's 10s default time limit)
	 so that if a forked process is suspended on failure instead of unwinding,
	 the test finishes promptly instead of hitting TestTookTooMuchTime."
	[
		self deny: (s1 waitTimeoutSeconds: 2).
		self deny: (s2 waitTimeoutSeconds: 2) ] ensure: [
		p1 terminate.
		p2 terminate ].
	self assert: p1stopped.
	self assert: p2stopped
]
