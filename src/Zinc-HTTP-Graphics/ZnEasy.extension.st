Extension { #name : 'ZnEasy' }

{ #category : '*Zinc-HTTP-Graphics' }
ZnEasy class >> getGif: urlObject [
	"self getGif: 'http://zn.stfx.eu/zn/Hot-Air-Balloon.gif'."

	^ self
		getImageOfType: ZnMimeType imageGif
		fromUrl: urlObject
]

{ #category : '*Zinc-HTTP-Graphics' }
ZnEasy class >> getImageOfType: mimeType fromUrl: urlObject [
	| client |
	(client := self client)
		url: urlObject;
		accept: mimeType;
		enforceHttpSuccess: true;
		enforceAcceptContentType: true;
		get.
	"ImageReadWriter does automatic type detection"
	^ ImageReadWriter formFromStream: client entity readStream
]

{ #category : '*Zinc-HTTP-Graphics' }
ZnEasy class >> getJpeg: urlObject [
	"self getJpeg: 'http://stfx.eu/sun-fire-x2100.jpg'."

	^ self
		getImageOfType: ZnMimeType imageJpeg
		fromUrl: urlObject
]

{ #category : '*Zinc-HTTP-Graphics' }
ZnEasy class >> getPng: urlObject [
	"self getPng: 'http://pharo.org/files/pharo.png'."
	"(self getPng: 'http://chart.googleapis.com/chart?cht=tx&chl=',
		'a^2+b^2=c^2' urlEncoded) asMorph openInHand."

	^ self
		getImageOfType: ZnMimeType imagePng
		fromUrl: urlObject
]
