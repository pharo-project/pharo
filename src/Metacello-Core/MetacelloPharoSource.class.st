"
I name the Pharo source: the repository holding the code of this image, at the commit it was built from. A project with no repository of its own, such as a bare `spec baseline: 'SUnit'`, is taken from there when nothing else names it.

Projects taken from me are written `pharo://`, never as the concrete repository: the registry keeps `pharo://`, and `MetacelloPlatform>>createRepository:` creates the concrete repository from my value each time it is asked.

## Examples

```
MetacelloPharoSource exampleOverride
```

## Design Rationale

- I am a dynamic variable, not a setting: a script binds me for its own run only (`Metacello>>pharoSource:`, the `--pharo-source` option of the command line). Nothing is kept in the image, so a build path never ships in a release image.
- Unbound, my value is the image's commit on GitHub (see `descriptionForVersion:`). The kernel and the code loaded from me always come from the same commit.
- An image without commit has no Pharo source: asking me is an error, never a guess at a branch.

## Life cycle

1. `MetacelloScriptEngine>>during:keepingRegistry:` binds me to the source the script was given, for the run of each action.
2. `MetacelloPlatform>>createRepository:` asks my value when it creates the repository of `pharo://`.
3. Without a binding, my `default` computes the image's commit on GitHub.
"
Class {
	#name : 'MetacelloPharoSource',
	#superclass : 'DynamicVariable',
	#category : 'Metacello-Core-Model',
	#package : 'Metacello-Core',
	#tag : 'Model'
}

{ #category : 'accessing' }
MetacelloPharoSource class >> descriptionForVersion: aSystemVersion [
	"The repository description of the Pharo source of an image of aSystemVersion: the commit it was built from, on GitHub"

	aSystemVersion commitHash isEmptyOrNil ifTrue: [
		MetacelloError signal:
			'This image has no Pharo source: it records no commit. Give one with --pharo-source=<repository> (Metacello>>pharoSource:)' ].
	^ 'github://pharo-project/pharo:' , aSystemVersion commitHash , '/src'
]

{ #category : 'accessing' }
MetacelloPharoSource class >> exampleOverride [
	"The Pharo source a script bound: a local checkout of the Pharo repository"

	<example>
	^ (self value: 'tonel:///path/to/pharo/src' during: [ self value ]) inspect
]

{ #category : 'accessing' }
MetacelloPharoSource class >> repositoryDescription [
	"How projects taken from the Pharo source write their repository, in specs and in the registry"

	^ 'pharo://'
]

{ #category : 'accessing' }
MetacelloPharoSource >> default [
	"Unbound, the Pharo source is the commit this image was built from, on GitHub"

	^ self class descriptionForVersion: SystemVersion current
]
