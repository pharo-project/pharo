"
I test the ZnEasy helpers that download an image and decode it into a Form.
"
Class {
	#name : 'ZnEasyGraphicsTest',
	#superclass : 'TestCase',
	#category : 'Zinc-HTTP-Graphics-Tests',
	#package : 'Zinc-HTTP-Graphics-Tests'
}

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetGif [

	| bytes |
	bytes := ByteArray streamContents: [ :stream |
		         GIFReadWriter putForm: (Form extent: 4 @ 4 depth: 8) onStream: stream ].
	self withServerDo: [ :server |
		| result |
		server onRequestRespond: [ :request |
			ZnResponse ok: (ZnEntity with: bytes type: ZnMimeType imageGif) ].
		result := ZnEasy getGif: server localUrl.
		self assert: result isForm.
		self assert: result extent equals: 4 @ 4 ]
]

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetJpeg [

	| bytes |
	bytes := ByteArray streamContents: [ :stream |
		         JPEGReadWriter putForm: (Form extent: 4 @ 4 depth: 8) onStream: stream ].
	self withServerDo: [ :server |
		| result |
		server onRequestRespond: [ :request |
			ZnResponse ok: (ZnEntity with: bytes type: ZnMimeType imageJpeg) ].
		result := ZnEasy getJpeg: server localUrl.
		self assert: result isForm.
		self assert: result extent equals: 4 @ 4 ]
]

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetPng [

	| bytes |
	bytes := ByteArray streamContents: [ :stream |
		         PNGReadWriter putForm: (Form extent: 4 @ 4 depth: 8) onStream: stream ].
	self withServerDo: [ :server |
		| result |
		server onRequestRespond: [ :request |
			ZnResponse ok: (ZnEntity with: bytes type: ZnMimeType imagePng) ].
		result := ZnEasy getPng: server localUrl.
		self assert: result isForm.
		self assert: result extent equals: 4 @ 4 ]
]

{ #category : 'private' }
ZnEasyGraphicsTest >> withServerDo: block [

	ZnServer withOSAssignedPortDo: block
]
