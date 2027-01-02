Extension { #name : 'Package' }

{ #category : '*Manifest-Core' }
Package >> packageComment [
	^ self packageManifestOrNil ifNil: [ '' ] ifNotNil: [ :manifest | manifest comment ]
]

{ #category : '*Manifest-Core' }
Package >> packageComment: aDescription [

	^ self packageManifest ifNil: [ '' ] ifNotNil: [ :manifest |
		  manifest comment: aDescription stamp: Date today mmddyyyy , ' '
			  ,
				  ((String streamContents: [ :s | Time now print24: true on: s ])
					   copyFrom: 1
					   to: 5) ]
]

{ #category : '*Manifest-Core' }
Package >> packageManifest [

	self definedClassesDo: [ :class | class isManifest ifTrue: [ ^ class ] ].
	^ TheManifestBuilder new createManifestNamed: self name
]
