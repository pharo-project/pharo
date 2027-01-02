"
Unit tests for binary file streams
"
Class {
	#name : 'BinaryFileStreamTest',
	#superclass : 'TestCase',
	#category : 'Files-Tests-Streams',
	#package : 'Files-Tests',
	#tag : 'Streams'
}

{ #category : 'private' }
BinaryFileStreamTest >> fileStreamForFileNamed: fileName [

	^ (File named: fileName) writeStream
]

{ #category : 'private' }
BinaryFileStreamTest >> killTestFile [

	(File named: 'testFile') exists
		ifTrue: [ (File named: 'testFile') delete ]
]

{ #category : 'running' }
BinaryFileStreamTest >> setUp [

	super setUp.
	self killTestFile
]

{ #category : 'running' }
BinaryFileStreamTest >> tearDown [

	self killTestFile.
	"We must ensure that files are collected before running other tests.
	In windows, we cannot open the same file twice."
	3 timesRepeat: [ Smalltalk garbageCollect ].
	super tearDown
]

{ #category : 'tests' }
BinaryFileStreamTest >> testEmptyFileIsAtEnd [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file atEnd
]

{ #category : 'tests' }
BinaryFileStreamTest >> testFileWithSomeBytesSizeIsNotZero [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	self assert: file position equals: 1.
	file nextPutAll: #[1 2 3].
	self assert: file position equals: 4.
	file nextPut: 1.
	self assert: file position equals: 5
]

{ #category : 'tests' }
BinaryFileStreamTest >> testFullFileIsAtEnd [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	self assert: file atEnd
]

{ #category : 'tests' }
BinaryFileStreamTest >> testNewLine [

	| stream |
	stream := self fileStreamForFileNamed: 'testFile'.
	stream
		nextPut: 1;
		newLine;
		close.

	stream := self fileStreamForFileNamed: 'testFile'.
	self assert: stream upToEnd equals: #[ 1 ] , OSPlatform current lineEnding asByteArray
]

{ #category : 'tests' }
BinaryFileStreamTest >> testOpenFile [

	self fileStreamForFileNamed: 'testFile'.

	self assert: (File named: 'testFile') exists
]

{ #category : 'tests' }
BinaryFileStreamTest >> testPeekDoesNotAdvanceTheStream [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	file nextPut: 2.
	file nextPut: 3.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file position equals: 0.
	self assert: file peek equals: file peek.
	self assert: file position equals: 0
]

{ #category : 'tests' }
BinaryFileStreamTest >> testReadFullFileIsAtEnd [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	file next.
	self assert: file atEnd
]

{ #category : 'tests' }
BinaryFileStreamTest >> testReadLessThanAvailableYieldsJustRead [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	file nextPut: 2.
	file nextPut: 3.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: (file next:2) equals: #[1 2]
]

{ #category : 'tests' }
BinaryFileStreamTest >> testReadMoreThanAvailableYieldsOnlyAvailable [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	self assert: (file next:2) equals: #[].

	"then we put one element and we close it"
	file nextPut: 1.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: (file next:2) equals: #[1]
]

{ #category : 'tests' }
BinaryFileStreamTest >> testReadMultipleBytes [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	file nextPut: 2.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: (file next: 2) equals: #[1 2]
]

{ #category : 'tests' }
BinaryFileStreamTest >> testReadWhenNothingAvailableYieldsNil [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file next equals: nil
]

{ #category : 'tests' }
BinaryFileStreamTest >> testSkipLecture [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	file nextPut: 2.
	file nextPut: 3.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	file skip: 2.
	self assert: file next equals: 3
]

{ #category : 'tests' }
BinaryFileStreamTest >> testTruncateAtBeginningAndEnd [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPutAll: #[ 1 2 3 4 ].
	file truncate.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file upToEnd equals: #[ 1 2 3 4 ].
	file position: 0.
	file truncate.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file upToEnd equals: #[  ].
	file close
]

{ #category : 'tests' }
BinaryFileStreamTest >> testTruncateAtCurrentPosition [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPutAll: #[ 10 20 30 40 50 ].
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	file position: 3.
	file truncate.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file upToEnd equals: #[ 10 20 30 ].
	file close
]

{ #category : 'tests' }
BinaryFileStreamTest >> testTruncateToClampsPositionWhenPastNewEnd [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPutAll: #[ 10 20 30 40 50 60 ].
	file truncate: 3.
	self assert: file position equals: 3.
	file nextPut: 99.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file upToEnd equals: #[ 10 20 30 99 ].
	file close
]

{ #category : 'tests' }
BinaryFileStreamTest >> testTruncateViaBufferedWriteStream [

	| ref stream |
	ref := 'testFile' asFileReference.
	ref binaryWriteStreamDo: [ :out | out nextPutAll: #[ 11 22 33 44 55 ] ].
	stream := ZnBufferedWriteStream on: (self fileStreamForFileNamed: 'testFile').
	stream position: 2.
	stream truncate.
	stream close.

	self assert: (ref binaryReadStreamDo: [ :in | in upToEnd ]) equals: #[ 11 22 ]
]

{ #category : 'tests' }
BinaryFileStreamTest >> testWriteFromStartingAtCount [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file writeFrom: #[1 2 3] startingAt: 2 count: 2.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file next equals: 2.
	self assert: file next equals: 3
]

{ #category : 'tests' }
BinaryFileStreamTest >> testWriteMultipleBytes [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPutAll: #[1 2].
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file next equals: 1.
	self assert: file next equals: 2
]

{ #category : 'tests' }
BinaryFileStreamTest >> testWriteReadInt [

	| file |
	file := self fileStreamForFileNamed: 'testFile'.
	file nextPut: 1.
	file close.

	file := self fileStreamForFileNamed: 'testFile'.
	self assert: file next equals: 1
]

{ #category : 'tests' }
BinaryFileStreamTest >> testWriteToClosedFileFails [

	| fileStream |
	fileStream := self fileStreamForFileNamed: 'testFile'.
	fileStream close.
	self should: [ fileStream wrappedStream nextPut: 1 ] raise: Error
]
