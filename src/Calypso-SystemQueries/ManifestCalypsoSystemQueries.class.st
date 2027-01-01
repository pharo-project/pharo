"
I hold the queries on the code of Pharo: packages, classes, methods, variables, and how they relate, such as the senders of a message or the subclasses of a class.
The browsers of Calypso get everything they show from me.

## Entry points

```smalltalk
ClyNavigationEnvironment queryCurrentImageFor: (ClyMessageSendersQuery of: #printOn:)
```

- `ClyClassQuery`, `ClyMethodQuery`, `ClyPackageQuery` and `ClyVariableQuery` are the superclasses of the queries.
- `ClyPackageScope` and `ClyClassScope` limit a query to some packages or classes.
- `ClyMethodGroup` and `ClyClassGroup` are the groups shown in the panes, such as a protocol or a package tag.

## Interactions with other packages

*Depends on*:
- `Calypso-NavigationModel`, for the model of the queries.
- `Refactoring-Environment`, to browse only a part of the system.
- `ClassParser`, to read the package named in a class definition.

*Used by*: `Calypso-SystemTools-Core`, the browsers and the plugins of Calypso.

*Must not depend on*: the browsers. The queries must run without user interface.

## Extension points

`ClySystemEnvironmentPlugin` is subclassed to add method groups, class groups and properties. Each package `Calypso-SystemPlugins-*-Queries` holds such a plugin.
"
Class {
	#name : 'ManifestCalypsoSystemQueries',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemQueries-Manifest',
	#package : 'Calypso-SystemQueries',
	#tag : 'Manifest'
}
