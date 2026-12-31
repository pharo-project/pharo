"
I run tests for the tools. I take a test, a class, a suite, a package or a collection of them, and I add to `SUnit-Core` what a tool needs: announce the progress, run again the failures, shuffle the tests, or debug several failures one at a time.

```smalltalk
NewTestRunner run: SetTest
```

## Entry points

- `NewTestRunner` runs the tests and keeps the result.
- `AnnouncerTestRunner` also announces the progress, for a user interface.
- `NewCommandLineRunner` writes the results with a `Reporter`, in the console or in XML. The command `test` does not use it: that one is in `SUnit-Basic-CLI`.

## Interactions with other packages

*Used by*: `DrTests-TestsRunner` and `SystemCommands-SourceCodeCommands`.

## Extension points

- `ExecutionMode` is subclassed to change how each test is executed.
- `SuitePreparator` is subclassed to change the suite before the run, as `ShuffleSuitePreparator` does.
- `Reporter` is subclassed to write the results in another format.
"
Class {
	#name : 'ManifestTestRunnerCore',
	#superclass : 'PackageManifest',
	#category : 'TestRunner-Core-Manifest',
	#package : 'TestRunner-Core',
	#tag : 'Manifest'
}
