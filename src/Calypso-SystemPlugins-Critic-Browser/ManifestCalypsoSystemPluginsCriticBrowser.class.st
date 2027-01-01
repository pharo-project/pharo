"
I show the critiques of the code quality rules in the browsers of Calypso, in a table under the method, class or package shown, with commands to fix or ban them.

## Entry points

- `ClyCriticBrowserPlugin` adds the table to the tools of the browsers.
- `ClyCritiqueQuery` is the superclass of the queries that find the critiques of a scope.
- `ClyCritiqueCommand` is the superclass of the commands on a critique.

## Interactions with other packages

*Depends on*:
- `Renraku`, which runs the rules and gives the critiques.
- `Calypso-Browser` and `Calypso-SystemQueries`.

## Design Rationale

I hold the queries on the critiques too, unlike the other plugins of Calypso, which have a separate package for their queries.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsCriticBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-Critic-Browser-Manifest',
	#package : 'Calypso-SystemPlugins-Critic-Browser',
	#tag : 'Manifest'
}
