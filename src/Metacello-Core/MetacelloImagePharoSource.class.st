"
I am the Pharo source of the running image: the commit it was built from, on GitHub (`github://pharo-project/pharo:<commit>/src`). `MetacelloPharoSource image` creates me, and `MetacelloScriptEngine>>pharoSource` answers me when the script gave no Pharo source. See `MetacelloPharoSource` for the rest.

## Examples

```
MetacelloPharoSource exampleImage
```

## Design Rationale

- I keep the image's `SystemVersion` and compute my description when asked. An image without commit has no Pharo source: asking my description is an error pointing to `--pharo-source`, never a guess at a branch. A script that takes nothing from the Pharo source works in such an image.

"
Class {
	#name : 'MetacelloImagePharoSource',
	#superclass : 'MetacelloPharoSource',
	#instVars : [
		'version'
	],
	#category : 'Metacello-Core-Model',
	#package : 'Metacello-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
MetacelloImagePharoSource class >> version: aSystemVersion [

	^ self new setVersion: aSystemVersion
]

{ #category : 'accessing' }
MetacelloImagePharoSource >> description [
	"The commit the image was built from, on GitHub. Computed when asked: a script that takes nothing from the Pharo source works in an image without commit"

	^ self class descriptionForVersion: version
]

{ #category : 'printing' }
MetacelloImagePharoSource >> printOn: aStream [
	"Not the description: it is an error in an image without commit"

	aStream
		nextPutAll: self class name;
		nextPutAll: ' at commit ';
		print: version commitHash
]

{ #category : 'initialization' }
MetacelloImagePharoSource >> setVersion: aSystemVersion [

	version := aSystemVersion
]
