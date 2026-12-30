"
I hold the navigation model of Calypso: how to ask a system for some of its objects, get them page by page, and know when the answer changes.
I know nothing about classes and methods. `Calypso-SystemQueries` applies me to the code of Pharo.

## Entry points

- `ClyQuery` says which objects are wanted, and `ClyScope` where to look for them.
- `ClyNavigationEnvironment` runs the queries, keeps their results and updates them when the system changes.
- `ClyQueryResult` holds the objects found. Its subclasses sort them or turn them into `ClyBrowserItem`, which adds what a browser shows, such as a name and properties.
- `ClyAsyncQuery` runs a slow query in the background.

## Interactions with other packages

*Used by*: `Calypso-SystemQueries`, `Calypso-Browser` and the plugins of Calypso.

*Must not depend on*: the browsers, nor the queries on the code. I must work without user interface and over any kind of objects.

## Extension points

- `ClyQuery`, `ClyScope` and `ClyQueryResult` are subclassed to navigate other kinds of objects.
- `ClyEnvironmentPlugin` is subclassed to add properties to the items, such as ""this method is abstract"".
"
Class {
	#name : 'ManifestCalypsoNavigationModel',
	#superclass : 'PackageManifest',
	#category : 'Calypso-NavigationModel-Manifest',
	#package : 'Calypso-NavigationModel',
	#tag : 'Manifest'
}
