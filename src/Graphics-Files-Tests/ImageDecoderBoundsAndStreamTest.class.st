"
Regression tests for malformed binary bounds, signed top-down BMP headers, PNG chunk pre-allocation and palette bounds, GIF application extensions and LZW table limits, and JPEG compression buffer and stream EOF handling.
"
Class {
	#name : 'ImageDecoderBoundsAndStreamTest',
	#superclass : 'TestCase',
	#category : 'Graphics-Files-Tests',
	#package : 'Graphics-Files-Tests'
}

{ #category : 'helpers' }
ImageDecoderBoundsAndStreamTest >> pngChunkType: typeString data: payloadBytes [
	| crc |
	crc := ZipWriteStream updateCrc: 16rFFFFFFFF from: 1 to: 4 in: typeString.
	payloadBytes ifNotEmpty: [
		crc := ZipWriteStream updateCrc: crc from: 1 to: payloadBytes size in: payloadBytes ].
	crc := crc bitXor: 16rFFFFFFFF.
	^ ByteArray streamContents: [ :out |
		out
			uint32: payloadBytes size;
			nextPutAll: typeString asByteArray;
			nextPutAll: payloadBytes;
			uint32: crc ]
]

{ #category : 'helpers' }
ImageDecoderBoundsAndStreamTest >> pngHeaderWidth: w height: h bitDepth: depth colorType: cType [
	| ihdr |
	ihdr := ByteArray streamContents: [ :out |
		out
			uint32: w;
			uint32: h;
			nextPut: depth;
			nextPut: cType;
			nextPut: 0;
			nextPut: 0;
			nextPut: 0 ].
	^ self pngChunkType: 'IHDR' data: ihdr
]

{ #category : 'tests' }
ImageDecoderBoundsAndStreamTest >> testBmpTopDownNegativeHeightAndBoundedColorMap [
	| source bottomUpBytes topDownBytes decoded maliciousBmp |
	source := Form extent: 2 @ 2 depth: 32.
	source colorAt: 0 @ 0 put: Color red.
	source colorAt: 1 @ 0 put: Color red.
	source colorAt: 0 @ 1 put: Color blue.
	source colorAt: 1 @ 1 put: Color blue.

	bottomUpBytes := ByteArray streamContents: [ :out |
		(BMPReadWriter on: out) nextPutImage: source ].

	"Patch biHeight to -2 (0xFFFFFFFE little-endian) and swap the two 8-byte scanlines for top-down order"
	topDownBytes := bottomUpBytes copy.
	topDownBytes
		at: 23 put: 16rFE;
		at: 24 put: 16rFF;
		at: 25 put: 16rFF;
		at: 26 put: 16rFF.
	topDownBytes replaceFrom: 55 to: 62 with: (bottomUpBytes copyFrom: 63 to: 70) startingAt: 1.
	topDownBytes replaceFrom: 63 to: 70 with: (bottomUpBytes copyFrom: 55 to: 62) startingAt: 1.

	decoded := BMPReadWriter formFromStream: topDownBytes readStream.
	self assert: decoded extent equals: 2 @ 2.
	self assert: (decoded colorAt: 0 @ 0) red > 0.9.
	self assert: (decoded colorAt: 0 @ 1) blue > 0.9.

	"Crafted 8-bpp BMP with bfOffBits = 16rFFFFFFFF and truncated stream must fail fast without OOM"
	maliciousBmp := bottomUpBytes copyFrom: 1 to: 54.
	maliciousBmp
		at: 11 put: 16rFF;
		at: 12 put: 16rFF;
		at: 13 put: 16rFF;
		at: 14 put: 16rFF;
		at: 29 put: 8;
		at: 30 put: 0.
	self should: [ (BMPReadWriter on: maliciousBmp readStream) nextImage ] raise: Error.

	"24-bpp BMP with gap before bfOffBits (bfOffBits = 70, biSize = 40) skips gap to reach pixel data"
	maliciousBmp := ByteArray new: 74.
	maliciousBmp
		at: 1 put: $B asciiValue;
		at: 2 put: $M asciiValue;
		unsignedLongAt: 3 put: 74 bigEndian: false;
		unsignedLongAt: 11 put: 70 bigEndian: false;
		unsignedLongAt: 15 put: 40 bigEndian: false;
		unsignedLongAt: 19 put: 1 bigEndian: false;
		unsignedLongAt: 23 put: 1 bigEndian: false;
		unsignedShortAt: 27 put: 1 bigEndian: false;
		unsignedShortAt: 29 put: 24 bigEndian: false;
		at: 71 put: 0;
		at: 72 put: 0;
		at: 73 put: 255.
	decoded := (BMPReadWriter on: maliciousBmp readStream) nextImage.
	self assert: (decoded colorAt: 0 @ 0) equals: Color red.

	"understandsImageFormat answers false cleanly on non-BMP and malformed headers without raising"
	self deny: (BMPReadWriter on: #[ 137 80 ] readStream) understandsImageFormat.
	self deny: (BMPReadWriter on: #[ 66 77 1 2 3 ] readStream) understandsImageFormat
]

{ #category : 'tests' }
ImageDecoderBoundsAndStreamTest >> testGifApplicationExtensionExtraBytesAndLzwBounds [
	| reader extStream badDecoder |
	"14 header bytes (11 app + 3 extra), followed by 1 sub-block of 2 bytes and 0 terminator"
	extStream := ('!' asByteArray , #[ 255 14 ] , 'CUSTOMAP1.0XYZ' asByteArray , #[ 2 10 20 0 ]) readStream.
	extStream next. "consume '!'"
	reader := GIFReadWriter on: extStream.
	self
		shouldnt: [ reader readExtensionBlock: $! asInteger withFrame: AnimatedImageFrame new ]
		raise: MessageNotUnderstood.
	self assert: extStream atEnd.

	badDecoder := LzwGifDecoder new
		minimumCodeSize: 12;
		maxCode: 4096;
		codeStream: #[ 2 0 0 0 ] readStream;
		yourself.
	self should: [ badDecoder decode ] raise: Error.

	"Consecutive LZW CLEAR codes (4, 4, 1, 5 for minCodeSize=2) are legal in GIF89a"
	badDecoder := LzwGifDecoder new
		minimumCodeSize: 2;
		maxCode: 4096;
		codeStream: #[ 2 100 10 0 ] readStream;
		yourself.
	self assert: badDecoder decode equals: #[ 1 ].

	"Truncated GIF Application Extension signals clean EOF error rather than MNU on nil"
	self
		should: [
			[ (GIFReadWriter on: #[ 71 73 70 56 57 97 1 0 1 0 0 0 0 16r21 16rFF 11 65 66 ] readStream) nextImage ]
				on: MessageNotUnderstood
				do: [ :mnu | self fail: 'Unexpected MNU on truncated GIF' ] ]
		raise: Error
]

{ #category : 'tests' }
ImageDecoderBoundsAndStreamTest >> testJpegHighQualityNoisyCompressionAndReadStreamGuards [
	| noisy compressed decoded jpegStream |
	JPEGReadWriter primJPEGPluginIsPresent ifTrue: [
		noisy := Form extent: 16 @ 16 depth: 32.
		0 to: 15 do: [ :y |
			0 to: 15 do: [ :x |
				noisy
					colorAt: x @ y
					put: (Color
						r: (x * 73 + (y * 151) bitAnd: 255) / 255.0
						g: (x * 197 + (y * 53) bitAnd: 255) / 255.0
						b: (x * 31 + (y * 211) bitAnd: 255) / 255.0) ] ].
		compressed := JPEGReadWriter new compress: noisy quality: 100.
		self assert: compressed isNotEmpty.
		decoded := JPEGReadWriter formFromStream: compressed readStream.
		self assert: decoded extent equals: 16 @ 16 ].

	jpegStream := JPEGReadStream on: #[ 16rAB ].
	jpegStream reset.
	self assert: jpegStream fillBuffer equals: 8.
	self assert: (jpegStream getBits: 8) equals: 16rAB.
	self should: [ jpegStream getBits: 4 ] raise: Error.
	self should: [ jpegStream buildLookupTable: #[ ] counts: #(0 0 0 0) ] raise: Error
]

{ #category : 'tests' }
ImageDecoderBoundsAndStreamTest >> testPngRejectsHugeTruncatedChunkAndInvalidPaletteDependencies [
	| signature hugeChunk oversizePlte bkgdWithoutPlte trnsTooLong |
	signature := #[ 137 80 78 71 13 10 26 10 ].

	hugeChunk := signature
		, (self pngHeaderWidth: 2 height: 2 bitDepth: 8 colorType: 2)
		, #[ 16r7F 16rFF 16rFF 16rFF 73 68 65 84 1 2 3 4 ].
	self should: [ (PNGReadWriter on: hugeChunk readStream) nextImage ] raise: PNGFormatError.

	oversizePlte := signature
		, (self pngHeaderWidth: 2 height: 2 bitDepth: 8 colorType: 3)
		, (self pngChunkType: 'PLTE' data: (ByteArray new: 257 * 3))
		, (self pngChunkType: 'IEND' data: #[ ]).
	self should: [ (PNGReadWriter on: oversizePlte readStream) nextImage ] raise: PNGFormatError.

	bkgdWithoutPlte := signature
		, (self pngHeaderWidth: 2 height: 2 bitDepth: 8 colorType: 3)
		, (self pngChunkType: 'bKGD' data: #[ 0 ])
		, (self pngChunkType: 'IEND' data: #[ ]).
	self should: [ (PNGReadWriter on: bkgdWithoutPlte readStream) nextImage ] raise: PNGFormatError.

	trnsTooLong := signature
		, (self pngHeaderWidth: 2 height: 2 bitDepth: 8 colorType: 3)
		, (self pngChunkType: 'PLTE' data: #[ 255 0 0 0 255 0 ])
		, (self pngChunkType: 'tRNS' data: #[ 128 128 128 ])
		, (self pngChunkType: 'IEND' data: #[ ]).
	self should: [ (PNGReadWriter on: trnsTooLong readStream) nextImage ] raise: PNGFormatError
]

{ #category : 'tests' }
ImageDecoderBoundsAndStreamTest >> testPngToleratesRedundantAlphaTrnsAndAncillaryChunksAfterIdat [
	| basePng iendOffset withExtraAncillary decoded |
	basePng := ByteArray streamContents: [ :out |
		(PNGReadWriter on: out) nextPutImage: (Form extent: 2 @ 2 depth: 32) ].
	iendOffset := basePng size - 12.
	withExtraAncillary := (basePng first: iendOffset)
		, (self pngChunkType: 'tRNS' data: #[ 0 0 0 0 0 0 ])
		, (self pngChunkType: 'bKGD' data: #[ 0 255 0 255 0 255 ])
		, (basePng allButFirst: iendOffset).
	decoded := (PNGReadWriter on: withExtraAncillary readStream) nextImage.
	self assert: decoded extent equals: 2 @ 2
]
