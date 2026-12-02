"
I am the Pharo source: the repository holding the code of Pharo. A project with no repository of its own, such as a bare `spec baseline: 'SUnit'`, is taken from me when nothing else has it.

Projects taken from me are written `pharo://` in their specs and in the registry, never as my concrete repository. Whoever opens a repository is given me, and asks me for it (`repositoryFor:`): `pharo://` is my repository, anything else the platform's.

## Examples

```
MetacelloPharoSource exampleImage
MetacelloPharoSource exampleGiven
```

## Design Rationale

- I am a plain argument, passed from the script to whoever opens repositories. No global, no binding: a build path never ships in a release image, and each script reads the source it was given.
- Specs keep `pharo://`: one spec means the same in a script and in the registry. Only the code opening repositories needs to know me.
- `MetacelloPlatform>>createRepository:` refuses `pharo://`: the platform knows nothing of me, and a path that forgets to ask me fails loudly.
- I hold one description, given or built from the image's commit (`github://pharo-project/pharo:<commit>/src`). An image without commit has no Pharo source: `image` is an error pointing to `--pharo-source`, never a guess at a branch. Such an image needs `--pharo-source` for every script, since every script asks for its source.
- On GitHub I am always downloaded as a zip, cached per commit (see `repository`). A platform that clones github:// repositories, such as Iceberg's, would clone the whole Pharo repository instead.

## Life cycle

1. `Metacello>>pharoSource:` (the `--pharo-source` option of the command line) puts me in the script's options. Without it, `MetacelloScriptEngine>>pharoSource` answers the image's own (`MetacelloPharoSource image`).
2. The engine gives me to its loader (`MetacelloMonticelloLoader>>engine:`). Each resolver takes me from its engine when resolving starts (`MetacelloResolver>>pharoSource:`). The MVS graph and its source open repositories through their resolver (`MetacelloResolver>>repositoryFor:`).
3. They open repositories by asking me `repositoryFor:` (the loader through `MetacelloRepositorySpec>>createRepositoryWithPharoSource:`).

"
Class {
	#name : 'MetacelloPharoSource',
	#superclass : 'Object',
	#instVars : [
		'description'
	],
	#category : 'Metacello-Core-Model',
	#package : 'Metacello-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
MetacelloPharoSource class >> description: aRepositoryDescription [
	"The Pharo source a script gives: a checkout of the Pharo repository, for instance"

	^ self new setDescription: aRepositoryDescription
]

{ #category : 'accessing' }
MetacelloPharoSource class >> descriptionForVersion: aSystemVersion [
	"The repository description of the Pharo source of an image of aSystemVersion: the commit it was built from, on GitHub"

	aSystemVersion commitHash isEmptyOrNil ifTrue: [
		MetacelloError signal:
			'This image has no Pharo source: it records no commit. Give one with --pharo-source=<repository> (Metacello>>pharoSource:)' ].
	^ 'github://pharo-project/pharo:' , aSystemVersion commitHash , '/src'
]

{ #category : 'examples' }
MetacelloPharoSource class >> exampleGiven [
	"The Pharo source a script gives: a local checkout of the Pharo repository"

	<example>
	^ (self description: 'tonel:///path/to/pharo/src') inspect
]

{ #category : 'examples' }
MetacelloPharoSource class >> exampleImage [
	"The Pharo source of this image"

	<example>
	^ self image inspect
]

{ #category : 'instance creation' }
MetacelloPharoSource class >> image [
	"The Pharo source of this image: the commit it was built from, on GitHub. An image without commit has none (see descriptionForVersion:)"

	^ self description: (self descriptionForVersion: SystemVersion current)
]

{ #category : 'accessing' }
MetacelloPharoSource class >> repositoryDescription [
	"How projects taken from the Pharo source write their repository, in specs and in the registry"

	^ 'pharo://'
]

{ #category : 'accessing' }
MetacelloPharoSource >> description [
	"The description of the repository holding the Pharo source"

	^ description
]

{ #category : 'printing' }
MetacelloPharoSource >> printOn: aStream [

	super printOn: aStream.
	aStream
		nextPutAll: ' on ';
		nextPutAll: self description
]

{ #category : 'repository creation' }
MetacelloPharoSource >> repository [
	"The repository holding the Pharo source. On GitHub it is always downloaded as a zip, cached per commit: a platform that clones github:// repositories, such as Iceberg's, would clone the whole Pharo repository instead"

	| spec |
	spec := MetacelloRepositorySpec description: self description.
	spec type = 'github' ifTrue: [ ^ MCGitHubRepository location: spec description ].
	^ MetacelloPlatform current createRepository: spec
]

{ #category : 'repository creation' }
MetacelloPharoSource >> repositoryFor: aRepositorySpec [
	"The repository aRepositorySpec names, as Metacello's platform creates it: mine when it writes pharo://"

	aRepositorySpec type = 'pharo' ifFalse: [ ^ MetacelloPlatform current createRepository: aRepositorySpec ].
	^ self repository
]

{ #category : 'initialization' }
MetacelloPharoSource >> setDescription: aRepositoryDescription [

	description := aRepositoryDescription
]
