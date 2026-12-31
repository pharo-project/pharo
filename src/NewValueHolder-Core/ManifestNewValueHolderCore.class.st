"
I hold the value holders: objects that keep a value and tell when it changes, so that two parts of a user interface stay synchronized.

## Entry points

```smalltalk
| holder |
holder := 1 asValueHolder.
holder whenChangedDo: [ :newValue | self inform: newValue printString ].
holder value: 2
```

- `NewValueHolder` holds any object. It stops the infinite loops, when two holders update each other.
- `CollectionValueHolder` also tells when an element is added or removed. `DictionaryValueHolder` holds a dictionary.
- `SelectionValueHolder` holds the selection of a list: an object and its index.
- `ValueHolder` is older and simpler: it only sends `changed: #contents` to its dependents.

## Interactions with other packages

*Depends on*: `System-Model`, for the superclass `Model`, which sends the announcements.

*Used by*: Spec, mostly.
"
Class {
	#name : 'ManifestNewValueHolderCore',
	#superclass : 'PackageManifest',
	#category : 'NewValueHolder-Core-Manifest',
	#package : 'NewValueHolder-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestNewValueHolderCore class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams')
]
