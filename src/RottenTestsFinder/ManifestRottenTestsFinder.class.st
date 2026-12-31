"
I find the rotten green tests: the tests that pass, but hold an assertion that never runs.

```smalltalk
RottenTestsFinder analyze: SetTest suite
```

I look for the assertions in the source of a test and of the helpers it calls, then I run it with metalinks to know which ones are reached.

## Interactions with other packages

*Depends on*: `Reflectivity`, for the metalinks, and `SUnit-Visitor`, to walk the tests.

*Used by*: `DrTests-RottenGreenTestsFinder`, which shows my results in `DrTests`.
"
Class {
	#name : 'ManifestRottenTestsFinder',
	#superclass : 'PackageManifest',
	#category : 'RottenTestsFinder-Manifest',
	#package : 'RottenTestsFinder',
	#tag : 'Manifest'
}
