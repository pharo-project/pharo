"
I hold the conditions that a refactoring checks before it changes the code, such as ""this class has no subclass"" or ""this method has no sender"". Each condition is a class.

A condition knows which objects break it, so that a tool can show them to the user, and not only that the check failed.

## Interactions with other packages

*Depends on*: `Refactoring-Core`, for the model on which the conditions are checked and for their superclasses, such as `RBNewAbstractCondition`.

*Used by*: `Refactoring-Transformations`.

## Extension points

A new condition is a subclass of `ReReifiedCondition`, or of a more precise class such as `ReClassesCondition` or `ReMethodsCondition`.
The old conditions, made with blocks, are the class-side messages of `RBCondition`, in `Refactoring-Core`.
"
Class {
	#name : 'ManifestRefactoringConditions',
	#superclass : 'PackageManifest',
	#category : 'Refactoring-Conditions-Manifest',
	#package : 'Refactoring-Conditions',
	#tag : 'Manifest'
}
