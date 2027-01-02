"
I test that the test services are told about a Halt.
I only reuse the setup of my superclass: SUnit doesn't inherit tests from a concrete class.
"
Class {
	#name : 'TestExecutionEnvironmentHaltTest',
	#superclass : 'TestExecutionEnvironmentTest',
	#category : 'SUnit-Tests-Core',
	#package : 'SUnit-Tests',
	#tag : 'Core'
}

{ #category : 'tests' }
TestExecutionEnvironmentHaltTest >> testNotifyTestServicesAboutHalt [

	| errorPassed expectedException |
	errorPassed := false.
	expectedException := Halt new messageText: 'test halt'.
	self runWithNoHandlers: [
			[ self runTestWith: [ expectedException signal ] ]
				on: Halt
				do: [ :actualException |
						errorPassed := true.
						self assert: actualException equals: expectedException.
						self assert: (self testService signaledExceptions includes: actualException) ] ].

	self assert: errorPassed
]
