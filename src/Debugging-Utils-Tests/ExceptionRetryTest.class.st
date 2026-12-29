"
I test retrying the code that signaled an exception: `Exception>>retry` and `Exception>>retryUsing:`.
"
Class {
	#name : 'ExceptionRetryTest',
	#superclass : 'TestCase',
	#category : 'Debugging-Utils-Tests',
	#package : 'Debugging-Utils-Tests'
}

{ #category : 'tests' }
ExceptionRetryTest >> testRetry [

	| tries result |
	tries := 0.
	result := [
	          tries := tries + 1.
	          tries = 1 ifTrue: [ Error signal ].
	          #done ]
		          on: Error
		          do: [ :error | error retry ].

	self assert: tries equals: 2.
	self assert: result equals: #done
]

{ #category : 'tests' }
ExceptionRetryTest >> testRetryUsing [

	| result |
	result := [
	          Error signal.
	          #original ]
		          on: Error
		          do: [ :error | error retryUsing: [ #alternative ] ].

	self assert: result equals: #alternative
]
