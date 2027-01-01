Extension { #name : 'RGEnvironment' }

{ #category : '*Ring-ChunkImporter' }
RGEnvironment >> compileANewClassFrom: aString notifying: aMorph startingFrom: aClass [
	| importer |

	importer := RGChunkImporter new.
	importer environment: self environment.
	importer fileInFrom: (aString, '!') readStream.

	^ aClass
]
