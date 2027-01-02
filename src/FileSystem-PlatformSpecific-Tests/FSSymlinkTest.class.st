Class {
	#name : 'FSSymlinkTest',
	#superclass : 'TestCase',
	#category : 'FileSystem-PlatformSpecific-Tests',
	#package : 'FileSystem-PlatformSpecific-Tests'
}

{ #category : 'tests' }
FSSymlinkTest >> testCanonicalizeChainedRelativeSymlinksBeforeParent [

	| tempDir startDir midDir realDir deepDir marker frontLink hopLink absLink resolved status |
	OSPlatform current isWindows ifTrue: [ ^ self ].

	tempDir := FileReference newTempFilePrefix: 'testChainedSymlink' suffix: 'dir'.
	[
		tempDir ensureCreateDirectory.
		startDir := (tempDir / 'start') ensureCreateDirectory.
		midDir := (tempDir / 'mid') ensureCreateDirectory.
		realDir := (tempDir / 'real') ensureCreateDirectory.
		deepDir := (realDir / 'deep') ensureCreateDirectory.
		marker := (realDir / 'marker')
			writeStreamDo: [ :s | s nextPutAll: 'real-marker' ];
			yourself.
		(midDir / 'marker') writeStreamDo: [ :s | s nextPutAll: 'mid-marker' ].

		hopLink := midDir / 'hop'.
		status := LibC uniqueInstance system: 'ln -s ../real/deep ' , hopLink fullName.
		self assert: status equals: 0.
		frontLink := startDir / 'front'.
		status := LibC uniqueInstance system: 'ln -s ../mid/hop ' , frontLink fullName.
		self assert: status equals: 0.

		resolved := (frontLink / '..' / 'marker') canonicalize.
		self assert: resolved path equals: marker canonicalize path.
		self assert: resolved contents equals: 'real-marker'.

		absLink := tempDir / 'absLink'.
		status := LibC uniqueInstance system: 'ln -s ' , frontLink fullName , '/../marker ' , absLink fullName.
		self assert: status equals: 0.
		self assert: absLink targetFileReference path equals: marker canonicalize path ]
		ensure: [ tempDir ensureDeleteAll ]
]

{ #category : 'tests' }
FSSymlinkTest >> testDeleteSymbolicLink [
	"The delete visitor should not follow symbolic links and should delete them as a file."
	| tempDir aDir bDir symbolicLink symlinkCommand status |

	OSPlatform current isWindows ifTrue: [ ^ self ].

	[ tempDir := FileReference newTempFilePrefix: 'testSymbolLinkTargetPath' suffix: 'dir'.
	self deny: tempDir exists.
	tempDir ensureCreateDirectory.
	aDir := tempDir / 'a'.
	bDir := tempDir / 'a/b'.
	(bDir / 'c/d') ensureCreateDirectory.
	symbolicLink := bDir / 'c/sl'.

	symlinkCommand := 'cd ', (bDir / 'c') fullName, ' && ln -s ', aDir fullName, ' sl'.
	status := LibC uniqueInstance system: symlinkCommand.
	status = 0 ifFalse: [ self error: 'Unable to create symbolic link' ].

	self assert: symbolicLink isSymlink.
	self assert: symbolicLink isDirectory.
	self assert: symbolicLink targetFileReference equals: aDir.
	bDir ensureDeleteAll.
	self assert: aDir exists.
	self deny: bDir exists ]
			ensure: [ tempDir ensureDeleteAll ].

]

{ #category : 'tests' }
FSSymlinkTest >> testRelativeSymbolicLinkCanonicalize [
	| tempDir dDir symbolicLink symlinkCommand status |

	OSPlatform current isWindows ifTrue: [ ^ self ].

	[ tempDir := FileReference newTempFilePrefix: 'testRelativeSymlinkCanon' suffix: 'dir'.
	tempDir ensureCreateDirectory.
	dDir := tempDir / 'a/b/c/d'.
	dDir ensureCreateDirectory.
	symbolicLink := tempDir / 'a/sl'.

	symlinkCommand := 'cd ', (tempDir / 'a') fullName, ' && ln -s b/c/d sl'.
	status := LibC uniqueInstance system: symlinkCommand.
	status = 0 ifFalse: [ self error: 'Unable to create symbolic link' ].

	self assert: symbolicLink isSymlink.
	self assert: (tempDir / 'a/sl/../abc') canonicalize path
		equals: (tempDir / 'a/b/c/abc') path.

	"Symbolic link operations shouldn't raise an error if the target doesn't exist"
	dDir deleteAll.
	self assert: symbolicLink isSymlink.
	self assert: (tempDir / 'a/sl/../abc') canonicalize path
		equals: (tempDir / 'a/b/c/abc') path ]
			ensure: [ tempDir ensureDeleteAll ]
]

{ #category : 'tests' }
FSSymlinkTest >> testRelativeSymbolicLinkTargetPath [
	| tempDir file subDir linkAbs linkDotRel linkRel linkParentRel command status |

	OSPlatform current isWindows ifTrue: [ ^ self ].

	[ tempDir := FileReference newTempFilePrefix: 'testRelativeSymlinkTarget' suffix: 'dir'.
	tempDir ensureCreateDirectory.
	file := (tempDir / 'file') ensureCreateFile.
	subDir := (tempDir / 'sub') ensureCreateDirectory.
	linkAbs := tempDir / 'linkAbs'.
	linkDotRel := tempDir / 'linkDotRel'.
	linkRel := tempDir / 'linkRel'.
	linkParentRel := subDir / 'linkParentRel'.

	command := 'cd ', tempDir fullName,
		' && ln -s ', file fullName, ' linkAbs',
		' && ln -s ./file linkDotRel',
		' && ln -s file linkRel',
		' && ln -s ../file sub/linkParentRel'.
	status := LibC uniqueInstance system: command.
	status = 0 ifFalse: [ self error: 'Unable to create symbolic links' ].

	self assert: linkAbs symlinkEntry targetPath equals: file path.
	self assert: linkAbs symlinkEntry targetPath isAbsolute.

	self assert: linkDotRel symlinkEntry targetPath equals: (Path from: './file').
	self assert: linkDotRel symlinkEntry targetPath isRelative.
	self assert: (tempDir resolve: linkDotRel symlinkEntry targetPath) fullName equals: file fullName.
	self assert: linkDotRel targetFileReference equals: file.

	self assert: linkRel symlinkEntry targetPath equals: (Path from: 'file').
	self assert: linkRel symlinkEntry targetPath isRelative.
	self assert: (tempDir resolve: linkRel symlinkEntry targetPath) fullName equals: file fullName.
	self assert: linkRel targetFileReference equals: file.

	self assert: linkParentRel symlinkEntry targetPath equals: (Path from: '../file').
	self assert: linkParentRel symlinkEntry targetPath isRelative.
	self assert: linkParentRel targetFileReference equals: file ]
			ensure: [ tempDir ensureDeleteAll ]
]

{ #category : 'tests' }
FSSymlinkTest >> testSymbolicLink [
	"The delete visitor should not follow symbolic links and should delete them as a file."
	| tempDir aDir bDir symbolicLink symlinkCommand status |

	OSPlatform current isWindows ifTrue: [ ^ self ].

	[ tempDir := FileReference newTempFilePrefix: 'testSymbolLinkTargetPath' suffix: 'dir'.
	self deny: tempDir exists.
	tempDir ensureCreateDirectory.
	aDir := tempDir / 'a'.
	bDir := tempDir / 'a/b'.
	(bDir / 'c/d') ensureCreateDirectory.
	symbolicLink := bDir / 'c/sl'.

	symlinkCommand := 'cd ', (bDir / 'c') fullName, ' && ln -s ', aDir fullName, ' sl'.
	status := LibC uniqueInstance system: symlinkCommand.
	status = 0 ifFalse: [ self error: 'Unable to create symbolic link' ].

	self assert: symbolicLink isSymlink.
	self assert: symbolicLink isDirectory.
	self assert: symbolicLink targetFileReference equals: aDir.
	bDir ensureDeleteAll.
	self assert: aDir exists.
	self deny: bDir exists ]
			ensure: [ tempDir ensureDeleteAll ].

]

{ #category : 'tests' }
FSSymlinkTest >> testSymbolicLinkInMemory [
	"Confirm that in-memory files behave as expected with symbolic link requests.
	That is... symbolic links aren't supported, to #isSymlink always returns false and the targetFileReference is always the original file"
	| file |

	file := FileSystem memory root / 'a.file'.
	file writeStreamDo: [ :s | s << 'hello, world' ].

	self deny: file isSymlink.
	self assert: file targetFileReference equals: file.
]

{ #category : 'tests' }
FSSymlinkTest >> testSymbolicLinkTargetPath [
	
	| tempDir dDir symbolicLink symlinkCommand status |

	OSPlatform current isWindows ifTrue: [ ^ self ].

	[ tempDir := FileReference newTempFilePrefix: 'testSymbolLinkTargetPath' suffix: 'dir'.
	tempDir ensureCreateDirectory.
	dDir := tempDir / 'a/b/c/d'.
	dDir ensureCreateDirectory.
	symbolicLink := tempDir / 'a/sl'.

	symlinkCommand := 'cd ', (tempDir / 'a') fullName, ' && ln -s ', dDir fullName, ' sl'.
	status := LibC uniqueInstance system: symlinkCommand.
	status = 0 ifFalse: [ self error: 'Unable to create symbolic link' ].

	self assert: symbolicLink isSymlink.
	self assert: (tempDir / 'a/sl/../abc') canonicalize path
		equals: (tempDir / 'a/b/c/abc') path.

	"Symbolic link operations shouldn't raise an error if the target doesn't exist"
	dDir deleteAll.
	self assert: symbolicLink isSymlink.
	self assert: (tempDir / 'a/sl/../abc') canonicalize path
		equals: (tempDir / 'a/b/c/abc') path ]
			ensure: [ tempDir ensureDeleteAll ].

]


{ #category : 'tests' }
FSSymlinkTest >> testCanonicalizeCyclicSymlinkWithParent [

	| tempDir status |
	OSPlatform current isWindows ifTrue: [ ^ self ].

	[
		tempDir := FileReference newTempFilePrefix: 'testCyclicSymlinkParent' suffix: 'dir'.
		tempDir ensureCreateDirectory.

		"Self-referencing cycle through '..': loop -> loop/../x"
		status := LibC uniqueInstance system: 'cd ', tempDir fullName, ' && ln -s loop/../x loop'.
		self assert: status equals: 0.
		self assert: (tempDir / 'loop/../y') canonicalize path equals: (tempDir / 'y') path.
		self assert: (tempDir / 'loop') targetFileReference path equals: (tempDir / 'x') path.

		"Mutual cycle through '..': p1 -> p2/../q, p2 -> p1/../q"
		status := LibC uniqueInstance system: 'cd ', tempDir fullName, ' && ln -s p2/../q p1 && ln -s p1/../q p2'.
		self assert: status equals: 0.
		self assert: (tempDir / 'p1/../y') canonicalize path equals: (tempDir / 'y') path.
		self assert: (tempDir / 'p1') targetFileReference path equals: (tempDir / 'q') path
	] ensure: [ tempDir ifNotNil: [ tempDir ensureDeleteAll ] ]
]


{ #category : 'tests' }
FSSymlinkTest >> testCanonicalizeReusedSymlinkWithParent [

	| tempDir status |
	OSPlatform current isWindows ifTrue: [ ^ self ].

	[
		tempDir := FileReference newTempFilePrefix: 'testReusedSymlinkParent' suffix: 'dir'.
		tempDir ensureCreateDirectory.
		(tempDir / 'dir' / 'sub') ensureCreateDirectory.
		(tempDir / 'f') writeStreamDo: [ :s | s nextPutAll: 'top' ].
		(tempDir / 'dir' / 'f') writeStreamDo: [ :s | s nextPutAll: 'dir' ].

		status := LibC uniqueInstance system: 'cd ', tempDir fullName, ' && ln -s dir/sub L && ln -s L/../../L/../f viaL'.
		self assert: status equals: 0.

		self assert: (tempDir / 'L/../../L/../f') canonicalize path equals: (tempDir / 'dir' / 'f') path.
		self assert: (tempDir / 'viaL') targetFileReference path equals: (tempDir / 'dir' / 'f') path
	] ensure: [ tempDir ifNotNil: [ tempDir ensureDeleteAll ] ]
]
