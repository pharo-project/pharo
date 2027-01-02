"
I am a shared pool for the tests of the class definition printers.
"
Class {
	#name : 'MockPool',
	#superclass : 'SharedPool',
	#classVars : [
		'AnAuthor',
		'Gloups'
	],
	#category : 'ClassDefinitionPrinters-Tests-Mocks',
	#package : 'ClassDefinitionPrinters-Tests',
	#tag : 'Mocks'
}

{ #category : 'class initialization' }
MockPool class >> initialize [

	AnAuthor := 'Ducasse'.
	Gloups := 42
]
