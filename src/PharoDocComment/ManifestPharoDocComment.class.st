"
I handle the examples written in the comments of methods with `>>>`, such as `""3 + 4 >>> 7""`: an expression, and the result it must have.
The code editor colours them and shows an icon beside them, which tells if the example is right.

## Entry points

`pharoDocCommentNodes`, sent to a method, answers its examples. Each one is a `PharoDocCommentNode`, whose `expression` can be evaluated.

```smalltalk
(Object >> #>>>) pharoDocCommentNodes
```

## Interactions with other packages

*Depends on*: `Reflectivity-Tools` for the icons, `Shout` for the colours, and `OpalCompiler-Core` to evaluate the examples.

*Used by*: `PharoDocComment-Tests`, which turns the examples into tests, and `DrTests-CommentsToTests`.
"
Class {
	#name : 'ManifestPharoDocComment',
	#superclass : 'PackageManifest',
	#category : 'PharoDocComment-Manifest',
	#package : 'PharoDocComment',
	#tag : 'Manifest'
}
