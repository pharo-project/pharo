"
I hold the browser that shows the result of a query on the code in one list, such as the senders of a message or the references to a class.

## Entry points

```smalltalk
ClyQueryBrowserMorph openOn: (ClyMessageSendersQuery of: #printOn:)
```

I also hold the commands that open this browser from the others, such as `ClyShowMessageSenderCommand` and `ClyShowClassRefCommand`, and the ones that change the scope of the query.

## Interactions with other packages

*Depends on*: `Calypso-SystemTools-FullBrowser`, where I add my commands, `Calypso-SystemTools-Core`, `Calypso-Browser` and `Calypso-SystemQueries`.

*Used by*: `Calypso-SystemPlugins-Reflectivity-Browser` and `Calypso-SystemTools-OldToolCompatibillity`.
"
Class {
	#name : 'ManifestCalypsoSystemToolsQueryBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemTools-QueryBrowser-Manifest',
	#package : 'Calypso-SystemTools-QueryBrowser',
	#tag : 'Manifest'
}
