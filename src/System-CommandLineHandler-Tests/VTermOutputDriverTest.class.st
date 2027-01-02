"
I test `VTermOutputDriver`, the stream that the command line handlers use to write on the standard output and the standard error.
"
Class {
	#name : 'VTermOutputDriverTest',
	#superclass : 'TestCase',
	#category : 'System-CommandLineHandler-Tests-Base',
	#package : 'System-CommandLineHandler-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
VTermOutputDriverTest >> testNewLine [

	| bytes |
	bytes := ByteArray new writeStream.
	(VTermOutputDriver on: bytes)
		nextPutAll: 'one';
		newLine;
		nextPutAll: 'two';
		flush.
	self assert: bytes contents utf8Decoded equals: 'one' , OSPlatform current lineEnding , 'two'
]

{ #category : 'tests' }
VTermOutputDriverTest >> testPrintStackTrace [
	"A command line handler can print a stack trace on the standard error"

	| bytes |
	bytes := ByteArray new writeStream.
	thisContext printStackTraceOn: (VTermOutputDriver on: bytes).
	self assert: (bytes contents utf8Decoded includesSubstring: 'testPrintStackTrace' , OSPlatform current lineEnding)
]
