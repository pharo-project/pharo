"
I hold the tests of `FileSystem-Disk` that run on every operating system. I write on the disk.
The other tests are in `FileSystem-PlatformSpecific-Tests`, which subclasses my `FileSystemResolverTest`, and in `FileSystem-Tests-Attributes`.
"
Class {
	#name : 'ManifestFileSystemDiskTests',
	#superclass : 'PackageManifest',
	#category : 'FileSystem-Disk-Tests-Manifest',
	#package : 'FileSystem-Disk-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestFileSystemDiskTests class >> ruleAssertEqualSignIntoAssertEqualsV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#DiskFileSystemTest #testEqual #false)) #'2019-03-29T13:41:22.736554+01:00') )
]
