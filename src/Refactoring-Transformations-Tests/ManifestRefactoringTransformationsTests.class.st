"
I hold the tests of `Refactoring-Transformations`. The code they transform is in `Refactoring-DataForTesting`.
A test on the changes made to the model is a subclass of `RBAbstractRefactoringTest` or `RBAbstractTransformationTest`. The refactoring and the transformation that do the same thing share a parametrized test.
"
Class {
	#name : 'ManifestRefactoringTransformationsTests',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Transformations-Tests-Manifest',
	#package : 'Refactoring-Transformations-Tests',
	#tag : 'Manifest'
}
