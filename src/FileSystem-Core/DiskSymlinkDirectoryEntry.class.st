"
DiskSymlinkDirectoryEntry provides the same information as DiskDirectoryEntry, but for the symbolic link (and not the target file).

See DiskDirectoryEntry for more information.
"
Class {
	#name : 'DiskSymlinkDirectoryEntry',
	#superclass : 'DiskDirectoryEntry',
	#category : 'FileSystem-Core-Public',
	#package : 'FileSystem-Core',
	#tag : 'Public'
}

{ #category : 'accessing' }
DiskSymlinkDirectoryEntry >> rawTargetPath [
	"Answer the unresolved target Path stored in the symbolic link, or nil if the receiver is not a symbolic link."

	| fileString |
	fileString := self statAttributes first.
	^ fileString ifNotNil: [ reference fileSystem pathFromString: fileString ]
]

{ #category : 'private' }
DiskSymlinkDirectoryEntry >> resolvePath: anAbsolutePath maxHops: maxHops [
	| fs pending resolved hops |
	fs := reference fileSystem.
	pending := OrderedCollection withAll: anAbsolutePath segments.
	resolved := OrderedCollection new: pending size.
	hops := 0.
	[ pending isNotEmpty ] whileTrue: [
		| segment |
		segment := pending removeFirst.
		(segment isEmpty or: [ segment = '.' ]) ifFalse: [
			segment = '..'
				ifTrue: [ resolved ifNotEmpty: [ resolved removeLast ] ]
				ifFalse: [
					| candidate entry |
					candidate := fs referenceTo: (AbsolutePath withAll: (resolved copyWith: segment)).
					entry := candidate symlinkEntry.
					(entry isNotNil and: [ entry isSymlink and: [ pending isNotEmpty ] ])
						ifTrue: [
							| nextRaw |
							hops := hops + 1.
							hops > maxHops ifTrue: [
								FileException signal: 'Too many levels of symbolic links: ' , reference fullName ].
							nextRaw := entry rawTargetPath.
							nextRaw isAbsolute ifTrue: [ resolved removeAll ].
							pending addAllFirst: nextRaw segments ]
						ifFalse: [ resolved add: segment ] ] ] ].
	^ AbsolutePath withAll: resolved
]

{ #category : 'private - accessing' }
DiskSymlinkDirectoryEntry >> statAttributeMask [
	"Answer the mask used to retrieve lstat() attributes"

	^2r101
]

{ #category : 'accessing' }
DiskSymlinkDirectoryEntry >> targetPath [
	"Answer the Path pointing to the real file.
	If the receiver is a symbolic link, answer a file reference of the target.
	If not, answer the receivers file"

	| rawTargetPath baseTarget |
	rawTargetPath := self rawTargetPath ifNil: [ ^ reference path ].
	baseTarget := rawTargetPath isAbsolute
		ifTrue: [ rawTargetPath ]
		ifFalse: [ reference asAbsolute path parent resolvePath: rawTargetPath ].
	^ (baseTarget segments includes: '..')
		ifTrue: [ self resolvePath: baseTarget maxHops: 40 ]
		ifFalse: [ baseTarget canonicalize ]
]
