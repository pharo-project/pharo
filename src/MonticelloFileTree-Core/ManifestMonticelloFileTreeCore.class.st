"
I read and write packages in the FileTree format: a folder for each class and a file for each method, made to version Smalltalk code with git. It is specified by [Cypress](https://github.com/CampSmalltalk/Cypress).
Pharo now uses Tonel, with a file for each class. FileTree is still there for the projects that use it.

## Entry points

`MCFileTreeRepository` is a repository of Monticello in a folder. `MCFileTreeReader` and `MCFileTreeWriter` read and write the packages.

## Interactions with other packages

*Depends on*: `Monticello`, whose repository, reader and writer I subclass, and `STON-Core`, for the properties of the classes and packages.

*Used by*: `Iceberg-Libgit-Filetree`, `Metacello-Core`, for the repositories of this format, and `MonticelloRemoteRepositories`.
"
Class {
	#name : 'ManifestMonticelloFileTreeCore',
	#superclass : 'PackageManifest',
	#category : 'MonticelloFileTree-Core-Manifest',
	#package : 'MonticelloFileTree-Core',
	#tag : 'Manifest'
}
