"
I test that a script does not load again the packages of the Pharo version of the image that the image already has.

`BaselineOfTestPharoPackages` has a package of the image and a package that is not in the image. The scripts load with a `MetacelloTestLoader`, so nothing is fetched nor loaded.
"
Class {
	#name : 'MetacelloLoadedPharoPackagesTest',
	#superclass : 'MetacelloTestCase',
	#instVars : [
		'loader'
	],
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'private' }
MetacelloLoadedPharoPackagesTest >> loadedPackageNames [

	^ (loader loaded collect: [ :each | each key ]) asArray
]

{ #category : 'private' }
MetacelloLoadedPharoPackagesTest >> scriptFrom: aRepositoryDescription [

	^ Metacello new
		  baseline: 'TestPharoPackages';
		  repository: aRepositoryDescription;
		  loader: loader;
		  yourself
]

{ #category : 'running' }
MetacelloLoadedPharoPackagesTest >> setUp [

	super setUp.
	loader := MetacelloTestLoader new
]

{ #category : 'tests' }
MetacelloLoadedPharoPackagesTest >> testAPackageOfThePharoVersionInTheImageIsNotLoadedAgain [

	(self scriptFrom: MetacelloPharoVersion repositoryDescription) load.

	self assert: self loadedPackageNames equals: #( 'TestPackageNotInTheImage' )
]

{ #category : 'tests' }
MetacelloLoadedPharoPackagesTest >> testAPackageThatIsNotLoadedAgainDoesNotRunItsPostLoad [

	(self scriptFrom: MetacelloPharoVersion repositoryDescription) load.

	self assert: loader postLoaded asArray equals: #( 'TestPackageNotInTheImage' )
]

{ #category : 'tests' }
MetacelloLoadedPharoPackagesTest >> testIgnoreImageLoadsAgainThePackagesOfThePharoVersion [
	"The baseline too, and the postLoad of each package runs"

	(self scriptFrom: MetacelloPharoVersion repositoryDescription)
		ignoreImage;
		load.

	self assert: self loadedPackageNames equals: #( 'BaselineOfTestPharoPackages' 'Metacello-Core' 'TestPackageNotInTheImage' ).
	self assert: loader postLoaded asArray equals: #( 'Metacello-Core' 'TestPackageNotInTheImage' )
]

{ #category : 'tests' }
MetacelloLoadedPharoPackagesTest >> testPackagesOfAGivenPharoVersionAreAlwaysLoaded [
	"The code of that version may be different from the code of the image"

	(self scriptFrom: MetacelloPharoVersion repositoryDescription)
		pharoVersion: 'tonel://pharo-version';
		load.

	self assert: self loadedPackageNames equals: #( 'Metacello-Core' 'TestPackageNotInTheImage' )
]

{ #category : 'tests' }
MetacelloLoadedPharoPackagesTest >> testPackagesOfAnotherRepositoryAreAlwaysLoaded [

	(self scriptFrom: 'http://repo.com') load.

	self assert: self loadedPackageNames equals: #( 'Metacello-Core' 'TestPackageNotInTheImage' )
]

{ #category : 'tests' }
MetacelloLoadedPharoPackagesTest >> testThePlanKeepsThePackagesInTheImage [

	| packages |
	packages := OrderedCollection new.
	(self scriptFrom: MetacelloPharoVersion repositoryDescription) record packageDirectivesDo: [ :each |
		packages add: each packageName -> each isInImage ].

	self assert: packages asArray equals: {
			('Metacello-Core' -> true).
			('TestPackageNotInTheImage' -> false) }
]
