Class {
	#name : 'ChunkWriteStreamTest',
	#superclass : 'TestCase',
	#category : 'CodeExport-Tests-Utilities',
	#package : 'CodeExport-Tests',
	#tag : 'Utilities'
}

{ #category : 'tests' }
ChunkWriteStreamTest >> testNewLineOnFileStream [

	| file |
	file := FileSystem memory / 'chunks.st'.
	file writeStreamDo: [ :stream | (ChunkWriteStream on: stream) newLine ].

	self assert: file contents equals: String newLine
]
