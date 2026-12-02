Extension { #name : 'String' }

{ #category : '*Network-Mail' }
String >> asEmailHeaderString [
	^ self
]

{ #category : '*Network-Mail' }
String >> asMIMEType [
	^ self asZnMimeType
]
