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

	| url result |
	url := 'http://zn.stfx.eu/zn/Hot-Air-Balloon.gif'.
	result := ZnEasy getGif: url.
	self assert: result isForm
]

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetJpeg [

	| url result |
	url := 'http://stfx.eu/sun-fire-x2100.jpg'.
	result := ZnEasy getJpeg: url.
	self assert: result isForm
]

{ #category : 'tests' }
ZnEasyGraphicsTest >> testGetPng [

	| url result |
	url := 'http://pharo.org/web/files/pharo.png'.
	result := ZnEasy getPng: url.
	self assert: result isForm
]
