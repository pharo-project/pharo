"
I am a builder enhancer that applies only to the class named `ShClassBuiltByTheEnhancerMock`. Tests use me to check how the class builder selects its enhancer.
"
Class {
	#name : 'ShEnhancerMock',
	#superclass : 'ShDefaultBuilderEnhancer',
	#category : 'Shift-ClassBuilder-Tests-Mock',
	#package : 'Shift-ClassBuilder-Tests',
	#tag : 'Mock'
}

{ #category : 'testing' }
ShEnhancerMock class >> isApplicableFor: aBuilder [

	^ aBuilder name = #ShClassBuiltByTheEnhancerMock
]
