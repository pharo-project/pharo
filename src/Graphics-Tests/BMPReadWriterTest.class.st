"
SUnit tests for class BMPReadWriter
"
Class {
	#name : 'BMPReadWriterTest',
	#superclass : 'TestCase',
	#category : 'Graphics-Tests-Files',
	#package : 'Graphics-Tests',
	#tag : 'Files'
}

{ #category : 'data' }
BMPReadWriterTest >> bmpData16bit [
	"Created via:
		'bmptest16b.bmp' asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk24AAAAAAAAADYAAAAoAAAACAAAAAgAAAABABAAAAAAAIIAAADDDgAAww4AAAAAAAAAAAAA
4APgA+AD4AMfAB8AHwAfAOAD4APgA+ADHwAfAB8AHwDgA+AD/3//f/9//38fAB8A4APgA/9/
/3//f/9/HwAfAAAAAAD/f/9//3//fwB8AHwAAAAA/3//f/9//38AfAB8AAAAAAAAAAAAfAB8
AHwAfAAAAAAAAAAAAHwAfAB8AHwAAA=='
]

{ #category : 'data' }
BMPReadWriterTest >> bmpData24bit [
	"Created via:
		 'bmptest24.bmp' asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk32AAAAAAAAADYAAAAoAAAACAAAAAgAAAABABgAAAAAAAAAAADEDgAAxA4AAAAAAAAAAAAA
AP8AAP8AAP8AAP8A/wAA/wAA/wAA/wAAAP8AAP8AAP8AAP8A/wAA/wAA/wAA/wAAAP8AAP8A
/////////////////wAA/wAAAP8AAP8A/////////////////wAA/wAAAAAAAAAA////////
////////AAD/AAD/AAAAAAAA////////////////AAD/AAD/AAAAAAAAAAAAAAAAAAD/AAD/
AAD/AAD/AAAAAAAAAAAAAAAAAAD/AAD/AAD/AAD/'
]

{ #category : 'data' }
BMPReadWriterTest >> bmpData32bit [
	"Created via:
		'bmptest32b.bmp'asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk04AQAAAAAAADYAAAAoAAAACAAAAAgAAAABACAAAAAAAAIBAADDDgAAww4AAAAAAAAAAAAA
AP8AAAD/AAAA/wAAAP8AAP8AAAD/AAAA/wAAAP8AAAAA/wAAAP8AAAD/AAAA/wAA/wAAAP8A
AAD/AAAA/wAAAAD/AAAA/wAA////AP///wD///8A////AP8AAAD/AAAAAP8AAAD/AAD///8A
////AP///wD///8A/wAAAP8AAAAAAAAAAAAAAP///wD///8A////AP///wAAAP8AAAD/AAAA
AAAAAAAA////AP///wD///8A////AAAA/wAAAP8AAAAAAAAAAAAAAAAAAAAAAAAA/wAAAP8A
AAD/AAAA/wAAAAAAAAAAAAAAAAAAAAAAAAD/AAAA/wAAAP8AAAD/AAAA'
]

{ #category : 'data' }
BMPReadWriterTest >> bmpData4bit [
	"Created via:
		'bmptest4.bmp' asFileReference binaryReadStream upToEnd base64Encoded.
	"
	^ ZnBase64Encoder new decode: 'Qk12BAAAAAAAADYEAAAoAAAACAAAAAgAAAABAAgAAAAAAEAAAADEDgAAxA4AAAAAAAAAAAAA
AAAAAAAAgAAAgAAAAICAAIAAAACAAIAAgIAAAMDAwADA3MAA8MqmAAAgQAAAIGAAACCAAAAg
oAAAIMAAACDgAABAAAAAQCAAAEBAAABAYAAAQIAAAECgAABAwAAAQOAAAGAAAABgIAAAYEAA
AGBgAABggAAAYKAAAGDAAABg4AAAgAAAAIAgAACAQAAAgGAAAICAAACAoAAAgMAAAIDgAACg
AAAAoCAAAKBAAACgYAAAoIAAAKCgAACgwAAAoOAAAMAAAADAIAAAwEAAAMBgAADAgAAAwKAA
AMDAAADA4AAA4AAAAOAgAADgQAAA4GAAAOCAAADgoAAA4MAAAODgAEAAAABAACAAQABAAEAA
YABAAIAAQACgAEAAwABAAOAAQCAAAEAgIABAIEAAQCBgAEAggABAIKAAQCDAAEAg4ABAQAAA
QEAgAEBAQABAQGAAQECAAEBAoABAQMAAQEDgAEBgAABAYCAAQGBAAEBgYABAYIAAQGCgAEBg
wABAYOAAQIAAAECAIABAgEAAQIBgAECAgABAgKAAQIDAAECA4ABAoAAAQKAgAECgQABAoGAA
QKCAAECgoABAoMAAQKDgAEDAAABAwCAAQMBAAEDAYABAwIAAQMCgAEDAwABAwOAAQOAAAEDg
IABA4EAAQOBgAEDggABA4KAAQODAAEDg4ACAAAAAgAAgAIAAQACAAGAAgACAAIAAoACAAMAA
gADgAIAgAACAICAAgCBAAIAgYACAIIAAgCCgAIAgwACAIOAAgEAAAIBAIACAQEAAgEBgAIBA
gACAQKAAgEDAAIBA4ACAYAAAgGAgAIBgQACAYGAAgGCAAIBgoACAYMAAgGDgAICAAACAgCAA
gIBAAICAYACAgIAAgICgAICAwACAgOAAgKAAAICgIACAoEAAgKBgAICggACAoKAAgKDAAICg
4ACAwAAAgMAgAIDAQACAwGAAgMCAAIDAoACAwMAAgMDgAIDgAACA4CAAgOBAAIDgYACA4IAA
gOCgAIDgwACA4OAAwAAAAMAAIADAAEAAwABgAMAAgADAAKAAwADAAMAA4ADAIAAAwCAgAMAg
QADAIGAAwCCAAMAgoADAIMAAwCDgAMBAAADAQCAAwEBAAMBAYADAQIAAwECgAMBAwADAQOAA
wGAAAMBgIADAYEAAwGBgAMBggADAYKAAwGDAAMBg4ADAgAAAwIAgAMCAQADAgGAAwICAAMCA
oADAgMAAwIDgAMCgAADAoCAAwKBAAMCgYADAoIAAwKCgAMCgwADAoOAAwMAAAMDAIADAwEAA
wMBgAMDAgADAwKAA8Pv/AKSgoACAgIAAAAD/AAD/AAAA//8A/wAAAP8A/wD//wAA////APr6
+vr8/Pz8+vr6+vz8/Pz6+v/////8/Pr6//////z8AAD/////+fkAAP/////5+QAAAAD5+fn5
AAAAAPn5+fk='
]

{ #category : 'data' }
BMPReadWriterTest >> bmpData8bit [
	"Created via:
		 'bmptest8.bmp' asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk12BAAAAAAAADYEAAAoAAAACAAAAAgAAAABAAgAAAAAAEAAAADEDgAAxA4AAAAAAAAAAAAA
AAAAAAAAgAAAgAAAAICAAIAAAACAAIAAgIAAAMDAwADA3MAA8MqmAAAgQAAAIGAAACCAAAAg
oAAAIMAAACDgAABAAAAAQCAAAEBAAABAYAAAQIAAAECgAABAwAAAQOAAAGAAAABgIAAAYEAA
AGBgAABggAAAYKAAAGDAAABg4AAAgAAAAIAgAACAQAAAgGAAAICAAACAoAAAgMAAAIDgAACg
AAAAoCAAAKBAAACgYAAAoIAAAKCgAACgwAAAoOAAAMAAAADAIAAAwEAAAMBgAADAgAAAwKAA
AMDAAADA4AAA4AAAAOAgAADgQAAA4GAAAOCAAADgoAAA4MAAAODgAEAAAABAACAAQABAAEAA
YABAAIAAQACgAEAAwABAAOAAQCAAAEAgIABAIEAAQCBgAEAggABAIKAAQCDAAEAg4ABAQAAA
QEAgAEBAQABAQGAAQECAAEBAoABAQMAAQEDgAEBgAABAYCAAQGBAAEBgYABAYIAAQGCgAEBg
wABAYOAAQIAAAECAIABAgEAAQIBgAECAgABAgKAAQIDAAECA4ABAoAAAQKAgAECgQABAoGAA
QKCAAECgoABAoMAAQKDgAEDAAABAwCAAQMBAAEDAYABAwIAAQMCgAEDAwABAwOAAQOAAAEDg
IABA4EAAQOBgAEDggABA4KAAQODAAEDg4ACAAAAAgAAgAIAAQACAAGAAgACAAIAAoACAAMAA
gADgAIAgAACAICAAgCBAAIAgYACAIIAAgCCgAIAgwACAIOAAgEAAAIBAIACAQEAAgEBgAIBA
gACAQKAAgEDAAIBA4ACAYAAAgGAgAIBgQACAYGAAgGCAAIBgoACAYMAAgGDgAICAAACAgCAA
gIBAAICAYACAgIAAgICgAICAwACAgOAAgKAAAICgIACAoEAAgKBgAICggACAoKAAgKDAAICg
4ACAwAAAgMAgAIDAQACAwGAAgMCAAIDAoACAwMAAgMDgAIDgAACA4CAAgOBAAIDgYACA4IAA
gOCgAIDgwACA4OAAwAAAAMAAIADAAEAAwABgAMAAgADAAKAAwADAAMAA4ADAIAAAwCAgAMAg
QADAIGAAwCCAAMAgoADAIMAAwCDgAMBAAADAQCAAwEBAAMBAYADAQIAAwECgAMBAwADAQOAA
wGAAAMBgIADAYEAAwGBgAMBggADAYKAAwGDAAMBg4ADAgAAAwIAgAMCAQADAgGAAwICAAMCA
oADAgMAAwIDgAMCgAADAoCAAwKBAAMCgYADAoIAAwKCgAMCgwADAoOAAwMAAAMDAIADAwEAA
wMBgAMDAgADAwKAA8Pv/AKSgoACAgIAAAAD/AAD/AAAA//8A/wAAAP8A/wD//wAA////APr6
+vr8/Pz8+vr6+vz8/Pz6+v/////8/Pr6//////z8AAD/////+fkAAP/////5+QAAAAD5+fn5
AAAAAPn5+fk='
]

{ #category : 'data' }
BMPReadWriterTest >> bmpDataR5G6B5 [
	"This is a BMP file based on BitmapV4Header which is currently unsupported."
	"Created via:
		 'bmptest16-R5G6B5.bmp' asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk3IAAAAAAAAAEYAAAA4AAAACAAAAAgAAAABABAAAwAAAIIAAADDDgAAww4AAAAAAAAAAAAA
APgAAOAHAAAfAAAAAAAAAOAH4AfgB+AHHwAfAB8AHwDgB+AH4AfgBx8AHwAfAB8A4AfgB///
////////HwAfAOAH4Af//////////x8AHwAAAAAA//////////8A+AD4AAAAAP//////////
APgA+AAAAAAAAAAAAPgA+AD4APgAAAAAAAAAAAD4APgA+AD4AAA='
]

{ #category : 'data' }
BMPReadWriterTest >> bmpDataX4R4G4B4 [
	"This is a BMP file based on BitmapV4Header which is currently unsupported."
	"Created via:
		'bmptest16-X4R4G4B4.bmp' asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk3IAAAAAAAAAEYAAAA4AAAACAAAAAgAAAABABAAAwAAAIIAAADDDgAAww4AAAAAAAAAAAAA
AA8AAPAAAAAPAAAAAAAAAPAA8ADwAPAADwAPAA8ADwDwAPAA8ADwAA8ADwAPAA8A8ADwAP8P
/w//D/8PDwAPAPAA8AD/D/8P/w//Dw8ADwAAAAAA/w//D/8P/w8ADwAPAAAAAP8P/w//D/8P
AA8ADwAAAAAAAAAAAA8ADwAPAA8AAAAAAAAAAAAPAA8ADwAPAAA='
]

{ #category : 'data' }
BMPReadWriterTest >> bmpDataX8R8G8B8 [
	"This is a BMP file based on BitmapV4Header which is currently unsupported."
	"Created via:
		'bmptest32-X8R8G8B8.bmp' asFileReference binaryReadStream upToEnd base64Encoded
	"
	^ ZnBase64Encoder new decode: 'Qk1IAQAAAAAAAEYAAAA4AAAACAAAAAgAAAABACAAAwAAAAIBAADDDgAAww4AAAAAAAAAAAAA
AAAA/wAA/wAA/wAAAAAAAAAA/wAAAP8AAAD/AAAA/wAA/wAAAP8AAAD/AAAA/wAAAAD/AAAA
/wAAAP8AAAD/AAD/AAAA/wAAAP8AAAD/AAAAAP8AAAD/AAD///8A////AP///wD///8A/wAA
AP8AAAAA/wAAAP8AAP///wD///8A////AP///wD/AAAA/wAAAAAAAAAAAAAA////AP///wD/
//8A////AAAA/wAAAP8AAAAAAAAAAAD///8A////AP///wD///8AAAD/AAAA/wAAAAAAAAAA
AAAAAAAAAAAAAAD/AAAA/wAAAP8AAAD/AAAAAAAAAAAAAAAAAAAAAAAAAP8AAAD/AAAA/wAA
AP8AAA=='
]

{ #category : 'helpers' }
BMPReadWriterTest >> bmpRedBlueWithInfoHeaderSize: aSize bitCount: bitCount [
	"Answer the bytes of a 2x1 BMP showing red then blue, whose info header is aSize bytes long. An 8-bit image has a palette of red then blue; a 24-bit image stores the colors in its pixels"

	| paletteSize offset |
	paletteSize := bitCount = 8
		               ifTrue: [ 8 ]
		               ifFalse: [ 0 ].
	offset := 14 + aSize + paletteSize.
	^ ByteArray streamContents: [ :stream |
		  | littleEndian |
		  littleEndian := [ :value :count | 0 to: count - 1 do: [ :i | stream nextPut: ((value bitShift: -8 * i) bitAnd: 255) ] ].
		  stream nextPutAll: 'BM' asByteArray.
		  littleEndian value: offset + 8 value: 4.
		  littleEndian value: 0 value: 4.
		  littleEndian value: offset value: 4.
		  littleEndian value: aSize value: 4.
		  littleEndian value: 2 value: 4.
		  littleEndian value: 1 value: 4.
		  littleEndian value: 1 value: 2.
		  littleEndian value: bitCount value: 2.
		  littleEndian value: 0 value: 4.
		  littleEndian value: 8 value: 4.
		  littleEndian value: 2835 value: 4.
		  littleEndian value: 2835 value: 4.
		  littleEndian value: paletteSize // 4 value: 4.
		  littleEndian value: 0 value: 4.
		  aSize - 40 timesRepeat: [ stream nextPut: 0 ].
		  bitCount = 8
			  ifTrue: [
				  stream nextPutAll: #[ 0 0 255 0 255 0 0 0 ].
				  stream nextPutAll: #[ 0 1 0 0 0 0 0 0 ] ]
			  ifFalse: [ stream nextPutAll: #[ 0 0 255 255 0 0 0 0 ] ] ]
]

{ #category : 'helpers' }
BMPReadWriterTest >> colorsOfBmpWithInfoHeaderSize: aSize bitCount: bitCount [

	| form |
	form := (BMPReadWriter on: (self bmpRedBlueWithInfoHeaderSize: aSize bitCount: bitCount) readStream) nextImage.
	^ {
		  (form colorAt: 0 @ 0).
		  (form colorAt: 1 @ 0) }
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testBmp16Bit [
	| reader form |
	reader := BMPReadWriter new on: self bmpData16bit readStream.
	form := reader nextImage.
	"special black here to compensate for zero-is-transparent effect"
	self assert: (form colorAt: 7 @ 1) equals: Color red.
	self assert: (form colorAt: 1 @ 7) equals: Color green.
	self assert: (form colorAt: 7 @ 7) equals: Color blue.
	self assert: (form colorAt: 4 @ 4) equals: Color white.
	self assert: (form pixelValueAt: 1 @ 1) equals: 32768
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testBmp24Bit [
	| reader form |
	reader := BMPReadWriter new on: (ReadStream on: self bmpData24bit).
	form := reader nextImage.
	self assert: (form colorAt: 7 @ 1) equals: Color red.
	self assert: (form colorAt: 1 @ 7) equals: Color green.
	self assert: (form colorAt: 7 @ 7) equals: Color blue.
	self assert: (form colorAt: 4 @ 4) equals: Color white.
	self assert: (form pixelValueAt: 1 @ 1) equals: 16rFF000001
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testBmp32Bit [
	| reader form |
	reader := BMPReadWriter new on: self bmpData32bit readStream.
	form := reader nextImage.
	self assert: (form colorAt: 7 @ 1) equals: Color red.
	self assert: (form colorAt: 1 @ 7) equals: Color green.
	self assert: (form colorAt: 7 @ 7) equals: Color blue.
	self assert: (form colorAt: 4 @ 4) equals: Color white.
	self assert: (form pixelValueAt: 1 @ 1) equals: 4278190080
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testBmp4Bit [
	| reader form |
	reader := BMPReadWriter new on: self bmpData4bit readStream.
	form := reader nextImage.
	self assert: (form colorAt: 1 @ 1) equals: Color black.
	self assert: (form colorAt: 7 @ 1) equals: Color red.
	self assert: (form colorAt: 1 @ 7) equals: Color green.
	self assert: (form colorAt: 7 @ 7) equals: Color blue.
	self assert: (form colorAt: 4 @ 4) equals: Color white
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testBmp8Bit [
	| reader form |
	reader := BMPReadWriter new on: self bmpData8bit readStream.
	form := reader nextImage.
	self assert: (form colorAt: 1 @ 1) equals: Color black.
	self assert: (form colorAt: 7 @ 1) equals: Color red.
	self assert: (form colorAt: 1 @ 7) equals: Color green.
	self assert: (form colorAt: 7 @ 7) equals: Color blue.
	self assert: (form colorAt: 4 @ 4) equals: Color white
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testRead24BitBmpWithBasicInfoHeader [

	self assert: (self colorsOfBmpWithInfoHeaderSize: 40 bitCount: 24) equals: {
		Color red.
		Color blue }
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testRead24BitBmpWithV4InfoHeader [

	self assert: (self colorsOfBmpWithInfoHeaderSize: 108 bitCount: 24) equals: {
		Color red.
		Color blue }
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testRead24BitBmpWithV5InfoHeader [

	self assert: (self colorsOfBmpWithInfoHeaderSize: 124 bitCount: 24) equals: {
		Color red.
		Color blue }
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testRead8BitBmpWithBasicInfoHeader [

	self assert: (self colorsOfBmpWithInfoHeaderSize: 40 bitCount: 8) equals: {
		Color red.
		Color blue }
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testRead8BitBmpWithV4InfoHeader [

	self assert: (self colorsOfBmpWithInfoHeaderSize: 108 bitCount: 8) equals: {
		Color red.
		Color blue }
]

{ #category : 'tests - reading' }
BMPReadWriterTest >> testRead8BitBmpWithV5InfoHeader [

	self assert: (self colorsOfBmpWithInfoHeaderSize: 124 bitCount: 8) equals: {
		Color red.
		Color blue }
]

{ #category : 'tests - testing' }
BMPReadWriterTest >> testUnderstandsImageFormatAcceptsV4AndV5Headers [

	#( 40 108 124 ) do: [ :headerSize |
		| bytes posStream |
		bytes := self bmpRedBlueWithInfoHeaderSize: headerSize bitCount: 24.
		posStream := ZnPositionableReadStream on: bytes readStream.
		self assert: (posStream savingPositionDo: [
				 (BMPReadWriter on: posStream) understandsImageFormat ]).
		self assert: posStream position equals: 0 ]
]

{ #category : 'tests - testing' }
BMPReadWriterTest >> testUnderstandsImageFormatDoesNotOverflowPositionableStreamForNonBmp [

	| nonBmpBytes posStream |
	"Simulate a PNG-like stream whose bytes at offset 14..17 decode as a huge little-endian biSize (> 256)"
	nonBmpBytes := ByteArray new: 512 withAll: 16r42.
	nonBmpBytes at: 1 put: 16r89; at: 2 put: 16r50; at: 3 put: 16r4E; at: 4 put: 16r47.
	posStream := ZnPositionableReadStream on: nonBmpBytes readStream.

	self deny: (posStream savingPositionDo: [
			 (BMPReadWriter on: posStream) understandsImageFormat ]).
	self assert: posStream position equals: 0
]
