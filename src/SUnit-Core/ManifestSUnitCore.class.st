"
I am SUnit, the test framework of Pharo: how to write a test, and how to run it and collect the result.

## Entry points

- `TestCase` is subclassed to write tests: each method whose selector begins with `test` is a test.
- `TestSuite` groups tests and runs them. The result is a `TestResult`.
- `ParametrizedTestCase` runs the same tests with several configurations.
- `TestResource` keeps an object that is too slow to build for each test.
- `ClassFactoryForTestCase` creates classes for a test and removes them.

```smalltalk
SetTest suite run
```

## Interactions with other packages

*Used by*: all the test packages, and the tools that run tests: `TestRunner-Core`, `DrTests`, `SUnit-Basic-CLI` and `Calypso-SystemPlugins-SUnit-Browser`.

I have no user interface. A tool that shows the progress can listen to my announcements, such as `TestCaseEnded`.

## Extension points

- `TestAsserter` is subclassed by helpers that need the assertions without being a test.
- `TestExecutionService` is subclassed to watch the run of each test. `ProcessMonitorTestService`, for example, makes a test fail when a process that it forked has an error.

`TestExecutionEnvironment` runs each test with a time limit of 10 seconds. A test class changes it with `defaultTimeLimit`, on the class side.
"
Class {
	#name : 'ManifestSUnitCore',
	#superclass : 'PackageManifest',
	#category : 'SUnit-Core-Manifest',
	#package : 'SUnit-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSUnitCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
