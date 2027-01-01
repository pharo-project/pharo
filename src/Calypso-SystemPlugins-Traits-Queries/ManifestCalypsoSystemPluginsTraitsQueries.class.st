"
I add the traits to the queries of Calypso: which classes and traits use a trait, which traits a class uses, and which methods come from a trait.
`Calypso-SystemPlugins-Traits-Browser` shows them.

## Entry points

- `ClyTraitEnvironmentPlugin` marks the traits, their users and the methods they define.
- `ClyInheritedTraitScope` and `ClyTraitUserScope` limit a query to the traits of a class, or to the users of a trait.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsTraitsQueries',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-Traits-Queries-Manifest',
	#package : 'Calypso-SystemPlugins-Traits-Queries',
	#tag : 'Manifest'
}
