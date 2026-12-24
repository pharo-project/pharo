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
	bytes := ByteArray streamContents: [ :out |
		         GIFReadWriter
			         putForm: ((Form extent: 4 @ 4 depth: 8)
				          fillColor: Color blue;
				          yourself)
			         onStream: out ].
	self
		withServerServing: bytes
		type: ZnMimeType imageGif
		do: [ :url |
			| result |
			result := ZnEasy getGif: url.
			self assert: result isForm ]
]

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetJpeg [

	| bytes |
	bytes := ByteArray streamContents: [ :out |
		         JPEGReadWriter
			         putForm: ((Form extent: 4 @ 4 depth: 32)
				          fillColor: Color blue;
				          yourself)
			         onStream: out ].
	self
		withServerServing: bytes
		type: ZnMimeType imageJpeg
		do: [ :url |
			| result |
			result := ZnEasy getJpeg: url.
			self assert: result isForm ]
]

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetPng [

	| bytes |
	bytes := ByteArray streamContents: [ :out |
		         PNGReadWriter
			         putForm: ((Form extent: 4 @ 4 depth: 32)
				          fillColor: Color blue;
				          yourself)
			         onStream: out ].
	self
		withServerServing: bytes
		type: ZnMimeType imagePng
		do: [ :url |
			| result |
			result := ZnEasy getPng: url.
			self assert: result isForm ]
]

{ #category : 'private' }
ZnEasyGraphicsTest >> withServerServing: bytes type: mimeType do: aBlock [

	ZnServer withOSAssignedPortDo: [ :server |
		server onRequestRespond: [ :request |
			ZnResponse ok: (ZnEntity with: bytes type: mimeType) ].
		aBlock value: server localUrl ]
]
