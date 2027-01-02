"
I hold the tests of `FileSystem-Disk` that depend on the operating system: the symbolic links, `FileLocator` and the resolvers of each platform. The tests made for another platform than the current one do nothing or are skipped.
They call the C library through FFI, and write in the directory of temporary files.
"
Class {
	#name : 'ManifestFileSystemPlatformSpecificTests',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-PlatformSpecific-Tests-Manifest',
	#package : 'FileSystem-PlatformSpecific-Tests',
	#tag : 'Manifest'
}
