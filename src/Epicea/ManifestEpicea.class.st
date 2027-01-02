"
I record what happens to the code of the image (changes of classes, methods and packages, refactorings, evaluated expressions) in a log on disk, so that the user can see it, undo it, or find it again after a crash.

## Entry points

- `EpMonitor` listens to the system and writes the events. `EpMonitor current` is the one of the image, and `EpMonitor disableDuring: aBlock` stops the recording during a block.
- `EpLog` is a list of recorded events. `EpLog freshFromFile: aFileReference` reads a log from its file.
- `EpEvent` is the superclass of the events, and `EpCodeChange` of those that change the code.

## Interactions with other packages

*Depends on*:
- `Ombu`, to write the events on disk.
- `System-Announcements`, to know what changes.
- `Jobs`, to know which refactoring or load a change comes from.
- `Refactoring-Transformations`, to record the refactorings in a form that can be run again.

*Used by*: `NewTools-Epicea`, the browser of the logs.

*Must not depend on*: `NewTools-Epicea`, nor any other user interface.

## Extension points

A test class answers true to `shouldLogWithEpicea` when its changes must be recorded. By default, the tests are not.
"
Class {
	#name : 'ManifestEpicea',
	#superclass : 'PackageManifest',
	#category : 'Epicea-Manifest',
	#package : 'Epicea',
	#tag : 'Manifest'
}
