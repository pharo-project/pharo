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

{ #category : 'private - accessing' }
DiskSymlinkDirectoryEntry >> statAttributeMask [
	"Answer the mask used to retrieve lstat() attributes"

	^2r101
]

{ #category : 'accessing' }
DiskSymlinkDirectoryEntry >> targetPath [
	"Answer the Path pointing to the real file.
	If the receiver is a symbolic link, answer the target path as stored in the link (relative or absolute).
	If not, answer the receiver's path."

	| fileString |
	fileString := self statAttributes first.
	^fileString
		ifNil: [ reference path ]
		ifNotNil: [ reference fileSystem pathFromString: fileString ]
]
