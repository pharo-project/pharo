"
Tests for the GZipReadStream class
"
Class {
	#name : 'GZipReadStreamTest',
	#superclass : 'TestCase',
	#instVars : [
		'filesystem'
	],
	#category : 'Compression-Tests-Streams',
	#package : 'Compression-Tests',
	#tag : 'Streams'
}

{ #category : 'resources' }
GZipReadStreamTest class >> gzFileBytes [
	^ #[31 139 8 8 9 73 195 91 4 0 116 101 115 116 46 116 120 116 0 1 19 0 236 255 84 104 105 115 32 105 115 32 97 32 116 101 115 116 32 116 101 120 116 30 128 114 177 19 0 0 0]
]

{ #category : 'resources' }
GZipReadStreamTest class >> gzFileName [
	^ 'test.txt.gz'
]

{ #category : 'running' }
GZipReadStreamTest >> setUp [
	super setUp.
	filesystem := FileSystem memory
]

{ #category : 'helpers' }
GZipReadStreamTest >> singleStoredBlockGzipFor: aByteArray [

	| crc len nlen |
	len := aByteArray size.
	nlen := len bitXor: 16rFFFF.
	crc := (ZipWriteStream
		updateCrc: 16rFFFFFFFF
		from: 1
		to: len
		in: aByteArray) bitXor: 16rFFFFFFFF.
	^ ByteArray streamContents: [ :out |
		out nextPutAll: #[ 31 139 8 0 0 0 0 0 0 255 ].
		out nextPut: 1.
		out nextPut: (len bitAnd: 16rFF); nextPut: (len >> 8 bitAnd: 16rFF).
		out nextPut: (nlen bitAnd: 16rFF); nextPut: (nlen >> 8 bitAnd: 16rFF).
		out nextPutAll: aByteArray.
		0 to: 3 do: [ :i | out nextPut: (crc >> (i * 8) bitAnd: 16rFF) ].
		0 to: 3 do: [ :i | out nextPut: (len >> (i * 8) bitAnd: 16rFF) ] ]
]

{ #category : 'tests' }
GZipReadStreamTest >> testGzipDataStartsWithGzipMagic [
	"GZipConstants gzipMagic is 16r8B1F: the bytes 16r1F 16r8B read as a little-endian number (RFC 1952)"

	self assert: GZipConstants gzipMagic equals: 16r8B1F.
	self assert: (self class gzFileBytes first: 2) asByteArray equals: #[ 16r1F 16r8B ]
]

{ #category : 'tests' }
GZipReadStreamTest >> testMissingIsizeRaisesCRCError [

	| full |
	full := self class gzFileBytes.
	1 to: 4 do: [ :missing |
		| truncated |
		truncated := full first: full size - missing.
		self should: [ (GZipReadStream on: truncated) upToEnd ] raise: CRCError.
		self should: [ (GZipReadStream on: truncated readStream) upToEnd ] raise: CRCError ]
]

{ #category : 'tests' }
GZipReadStreamTest >> testResetOnByteArray [

	| stream first second |
	stream := GZipReadStream on: self class gzFileBytes.
	first := stream contents copy.
	stream reset.
	second := stream contents.
	self assert: second equals: first.
	self assert: second asString equals: 'This is a test text'
]

{ #category : 'tests' }
GZipReadStreamTest >> testResetOnLargeReadStream [

	| rng payload compressed stream first second |
	rng := Random seed: 42.
	payload := ByteArray new: 75000 streamContents: [ :s |
		75000 timesRepeat: [ s nextPut: (rng nextInteger: 256) - 1 ] ].
	compressed := ByteArray streamContents: [ :out |
		(GZipWriteStream on: out)
			nextPutAll: payload;
			close ].
	self assert: compressed size > (1 << 16).
	stream := GZipReadStream on: compressed readStream.
	first := stream contents copy.
	stream reset.
	second := stream contents.
	self assert: first equals: payload.
	self assert: second equals: payload
]

{ #category : 'tests' }
GZipReadStreamTest >> testResetOnReadStream [

	| stream first second |
	stream := GZipReadStream on: self class gzFileBytes readStream.
	first := stream contents copy.
	stream reset.
	second := stream contents.
	self assert: second equals: first.
	self assert: second asString equals: 'This is a test text'
]

{ #category : 'tests' }
GZipReadStreamTest >> testTrailerStraddling64KiBBoundaryOnReadStream [
	"Sweep the 8-byte GZIP trailer (CRC32 + ISIZE) across every byte offset around the 64 KiB source buffer boundary."

	65513 to: 65522 do: [ :payloadSize |
		| payload compressed |
		payload := ByteArray new: payloadSize withAll: 65.
		compressed := self singleStoredBlockGzipFor: payload.
		self assert: (GZipReadStream on: compressed readStream) upToEnd equals: payload ]
]

{ #category : 'tests' }
GZipReadStreamTest >> testUnzipTo [
	| gzFile txtFile return |
	[ (gzFile := filesystem workingDirectory / self class gzFileName)
		binaryWriteStreamDo: [ :stream | stream nextPutAll: self class gzFileBytes ].
	txtFile := filesystem workingDirectory / gzFile basenameWithoutExtension.

	return := GZipReadStream unzip: gzFile to: filesystem workingDirectory.
	self assert: return equals: gzFile basenameWithoutExtension.
	self assert: txtFile exists.
	self assert: txtFile contents equals: 'This is a test text' ]
		ensure: [ filesystem workingDirectory ensureDeleteAllChildren ]
]

{ #category : 'tests' }
GZipReadStreamTest >> testWrongIsizeRaisesCRCError [

	| corrupted |
	corrupted := self class gzFileBytes copy.
	corrupted at: corrupted size put: ((corrupted at: corrupted size) + 1 bitAnd: 16rFF).
	self should: [ (GZipReadStream on: corrupted) upToEnd ] raise: CRCError.
	self should: [ (GZipReadStream on: corrupted readStream) upToEnd ] raise: CRCError
]
