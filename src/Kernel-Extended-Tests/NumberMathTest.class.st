"
I test the operations that Math-Operations-Extensions adds to numbers.
Kernel-Tests can't have my tests, because it doesn't depend on that package.
"
Class {
	#name : 'NumberMathTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Extended-Tests-Math',
	#package : 'Kernel-Extended-Tests',
	#tag : 'Math'
}

{ #category : 'tests' }
NumberMathTest >> testPercent [
	self assert: 20 / 40 equals: 50 percent
]
