"
I hold the tests of `FileSystem-Core` and `FileSystem-Path`. I need `FileSystem-Disk`, and I write in the directory of temporary files.
`FileSystem-Disk-Tests` and `FileSystem-Memory-Tests` subclass my abstract test classes, such as `FileSystemTest` and `FileSystemHandleTest`, to run the same tests on each kind of file system.
"
Class {
	#name : 'ManifestFileSystemCoreTests',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Core-Tests-Manifest',
	#package : 'FileSystem-Core-Tests',
	#tag : 'Manifest'
}
