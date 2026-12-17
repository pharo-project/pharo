"
I am the Pharo version: the repository holding the code of Pharo. A project with no repository of its own, such as a bare `spec baseline: 'SUnit'`, is taken from me when nothing else has it.

Projects taken from me are written `pharo://` in their specs and in the registry, never as my concrete repository. The repository source of the resolver creates every repository (`MetacelloRepositorySource>>repositoryFor:`): for `pharo://` it takes my `repository`, for anything else the platform's.

## Examples

```
MetacelloPharoVersion exampleImage
MetacelloPharoVersion exampleGiven
```

## Design Rationale

- I am a plain argument, passed from the script to the resolver. No global, no binding: a build path never ships in a release image, and each script reads the source it was given.
- Specs keep `pharo://`: one spec means the same in a script and in the registry. Only the repository source needs to know me.
- The platform knows nothing of me: only the repository source creates `pharo://` repositories. A `pharo://` spec that reaches `MetacelloPlatform>>createRepository:` fails as an unknown repository type.
- I hold one description, given or built from the image's commit (`github://pharo-project/pharo:<commit>/src`). An image without commit has no Pharo version: `image` is an error pointing to `--pharo-version`, never a guess at a branch. Such an image needs `--pharo-version` for every script, since every script asks for its source.
- On GitHub I am always downloaded as a zip, cached per commit (see `repository`). A platform that clones github:// repositories, such as Iceberg's, would clone the whole Pharo repository instead.

## Life cycle

1. `Metacello>>pharoVersion:` (the `--pharo-version` option of the command line) puts me in the script's options. Without it, `MetacelloScriptEngine>>pharoVersion` answers the image's own (`MetacelloPharoVersion image`).
2. The engine gives me to its resolver when it hands it out (`MetacelloScriptEngine>>resolver`), which keeps me in its repository source (`MetacelloResolver>>pharoVersion:`).
3. The repository source creates every repository (`MetacelloRepositorySource>>repositoryFor:`), asking me my `repository` for `pharo://`. The resolvers read through it, and the loader (`MetacelloMonticelloLoader>>repositoryFor:`) asks the resolver.

"
Class {
	#name : 'MetacelloPharoVersion',
	#superclass : 'Object',
	#instVars : [
		'description'
	],
	#category : 'Metacello-Core-Model',
	#package : 'Metacello-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
MetacelloPharoVersion class >> description: aRepositoryDescription [
	"The Pharo version a script gives: a checkout of the Pharo repository, for instance"

	^ self new setDescription: aRepositoryDescription
]

{ #category : 'accessing' }
MetacelloPharoVersion class >> descriptionForVersion: aSystemVersion [
	"The repository description of the Pharo version of an image of aSystemVersion: the commit it was built from, on GitHub"

	aSystemVersion commitHash isEmptyOrNil ifTrue: [
		MetacelloError signal:
			'This image has no Pharo version: it records no commit. Give one with --pharo-version=<repository> (Metacello>>pharoVersion:)' ].
	^ 'github://pharo-project/pharo:' , aSystemVersion commitHash , '/src'
]

{ #category : 'examples' }
MetacelloPharoVersion class >> exampleGiven [
	"The Pharo version a script gives: a local checkout of the Pharo repository"

	<example>
	^ (self description: 'tonel:///path/to/pharo/src') inspect
]

{ #category : 'examples' }
MetacelloPharoVersion class >> exampleImage [
	"The Pharo version of this image"

	<example>
	^ self image inspect
]

{ #category : 'instance creation' }
MetacelloPharoVersion class >> image [
	"The Pharo version of this image: the commit it was built from, on GitHub. An image without commit has none (see descriptionForVersion:)"

	^ self description: (self descriptionForVersion: SystemVersion current)
]

{ #category : 'accessing' }
MetacelloPharoVersion class >> repositoryDescription [
	"How projects taken from the Pharo version write their repository, in specs and in the registry"

	^ 'pharo://'
]

{ #category : 'accessing' }
MetacelloPharoVersion >> description [
	"The description of the repository holding the Pharo version"

	^ description
]

{ #category : 'printing' }
MetacelloPharoVersion >> printOn: aStream [

	super printOn: aStream.
	aStream
		nextPutAll: ' on ';
		nextPutAll: self description
]

{ #category : 'repository creation' }
MetacelloPharoVersion >> repository [
	"The repository holding the Pharo version. On GitHub it is always downloaded as a zip, cached per commit: a platform that clones github:// repositories, such as Iceberg's, would clone the whole Pharo repository instead"

	| spec |
	spec := MetacelloRepositorySpec description: self description.
	spec type = 'github' ifTrue: [ ^ MCGitHubRepository location: spec description ].
	^ MetacelloPlatform current createRepository: spec
]

{ #category : 'initialization' }
MetacelloPharoVersion >> setDescription: aRepositoryDescription [

	description := aRepositoryDescription
]
