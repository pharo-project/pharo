"
I open a page in the web browser of the user, on Windows, macOS and Linux:

```smalltalk
WebBrowser openOn: 'https://pharo.org'
```

*Depends on*: `UnifiedFFI`, to run the command of the system that opens a page.

*Used by*: the tools that show a link, such as `Microdown-RichTextComposer` and `Iceberg-Plugin-GitHub`.

`Native-Browser` does the same for folders.
"
Class {
	#name : 'ManifestWebBrowserCore',
	#superclass : 'PackageManifest',
	#category : 'WebBrowser-Core-Manifest',
	#package : 'WebBrowser-Core',
	#tag : 'Manifest'
}
