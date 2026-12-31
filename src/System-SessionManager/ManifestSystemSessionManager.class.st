"
I manage the life of the image: what runs when it starts and when it stops, and its snapshot. A session starts with the image and ends when the image quits.

## Entry points

- `SessionManager default` keeps the startup and shutdown lists. Its class comment explains the categories and the priorities.
- `SessionManager default currentSession` answers the current session. An object can keep it, to know later if the image has restarted since.
- `SnapshotOperation` saves the image.

## Interactions with other packages

*Depends on*: `System-Announcements`, to follow the classes that are renamed or removed.

*Used by*: all the packages that must open an external resource again when the image starts, such as `FreeType`, `Ombu`, `FileSystem-Disk` and `UnifiedFFI`.

## Extension points

To run code at startup or shutdown, register a class with `SessionManager>>#registerUserClassNamed:` and define `startUp:` or `shutDown:` on its class side. The system, network, user interface and tool classes have their own messages, which run them in this order.
For another kind of handler, subclass `AbstractSessionHandler`.
"
Class {
	#name : 'ManifestSystemSessionManager',
	#superclass : 'PackageManifest',
	#category : 'System-SessionManager-Manifest',
	#package : 'System-SessionManager',
	#tag : 'Manifest'
}
