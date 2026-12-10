Class {
	#name : 'TextMorphTest',
	#superclass : 'ClassTestCase',
	#category : 'Morphic-Tests-Basic',
	#package : 'Morphic-Tests',
	#tag : 'Basic'
}

{ #category : 'coverage' }
TextMorphTest >> classToBeTested [

	^ TextMorph
]

{ #category : 'tests' }
TextMorphTest >> testInitialize [
	"For now, just make sure initialization doesn't throw exception"

	TextMorph initialize
]
