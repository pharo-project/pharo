"
I'm a module defining access to standard LibC. 
I'm available under Linux and OSX.
Under windows I provide similar functionality through the functions defined in msvcrt.dll
"
Class {
	#name : 'LibC',
	#superclass : 'FFILibrary',
	#pools : [
		'LibCTypes'
	],
	#category : 'UnifiedFFI-Libraries',
	#package : 'UnifiedFFI',
	#tag : 'Libraries'
}

{ #category : 'api - accessing' }
LibC class >> fgetc: aCStream [
	"Get character from the given C stream."

	^self uniqueInstance fgetc: aCStream
]

{ #category : 'api - misc' }
LibC class >> memCopy: from to: to size: size [
	^ self uniqueInstance
		memCopy: from
		to: to
		size: size
]

{ #category : 'api - piping' }
LibC class >> pipe: command mode: mode [
	"Initiate pipe streams to or from a process."

	^ self uniqueInstance pipe: command mode: mode
]

{ #category : 'api - piping' }
LibC class >> pipeClose: stream [
	"Close the given pipe stream."

	^ self uniqueInstance pipeClose: stream
]

{ #category : 'process actions' }
LibC class >> resultOfCommand: aCommand [

	^self uniqueInstance resultOfCommand: aCommand
]

{ #category : 'process actions' }
LibC class >> runCommand: aCommand [

	^self uniqueInstance system: aCommand
]

{ #category : 'api - misc' }
LibC class >> system: command [
	^ self uniqueInstance system: command
]

{ #category : 'api - input/output' }
LibC >> close: fildes [

	^ self ffiCall: #(int close(int fildes))
]

{ #category : 'api - processes' }
LibC >> currentProcessId [
	"Returns the process identifier (PID) of the calling process."

	 ^self ffiCall: #(pid_t getpid(void))
]

{ #category : 'api - accessing' }
LibC >> ffiFgetc: stream [

	^ self ffiCall: #(int fgetc(void* stream))
]

{ #category : 'api - piping' }
LibC >> ffiPipeClose: stream [

	^ self ffiCall: (OSPlatform current isWindows
		ifTrue: [ #(int _pclose(void* stream)) ]
		ifFalse: [ #(int pclose(void* stream)) ])
]

{ #category : 'api - accessing' }
LibC >> fgetc: stream [
	"Get character from stream, returning byte value 0..255 or -1 on EOF/error."

	(stream isNil or: [ stream isNull ])
		ifTrue: [ self error: 'Cannot read from NULL stream' ].
	^ self ffiFgetc: stream
]

{ #category : 'api - accessing' }
LibC >> getpid [
	"Get PID of current process."

	 ^self ffiCall: #(pid_t getpid(void))
]

{ #category : 'api - pseudo-terminals' }
LibC >> grantpt: fildes [

	^ self ffiCall: #(int grantpt(int fildes))
]

{ #category : 'private - accessing' }
LibC >> macLibraryName [
	^ 'libc.dylib'
]

{ #category : 'api - misc' }
LibC >> memCopy: src to: dest size: n [
	^ self
		ffiCall: #(#void #* #memcpy #(#void #* #dest #, #const #void #* #src #, #size_t #n))
]

{ #category : 'api - misc' }
LibC >> mkstemp: template [

	^ self ffiCall: #(int mkstemp #(char* template))
]

{ #category : 'api - processes' }
LibC >> parentProcessId [
	"Returns the process ID of the parent of the calling process."

	 ^self ffiCall: #(pid_t getppid(void))
]

{ #category : 'api - piping' }
LibC >> pipe: command mode: mode [
	"Initiate pipe streams to or from a process."

	^self ffiCall: (OSPlatform current isWindows
							ifTrue:  [ #(void* _popen(char* command, char* mode)) ]
							ifFalse: [ #(void* popen(char* command, char* mode)) ])
]

{ #category : 'api - piping' }
LibC >> pipeClose: stream [
	"Close the given pipe stream."

	(stream isNil or: [ stream isNull ])
		ifTrue: [ self error: 'Cannot close NULL stream' ].
	^ self ffiPipeClose: stream
]

{ #category : 'api - pseudo-terminals' }
LibC >> posix_openpt: oflag [

	^ self ffiCall: #(int posix_openpt(int oflag))
]

{ #category : 'api - input/output' }
LibC >> read: fildes buffer: buf size: nbyte [

	^ self ffiCall: #(ssize_t read(int fildes, void* buf, size_t nbyte))
]

{ #category : 'process actions' }
LibC >> resultOfCommand: cmd [
	| file last bytes |
	file := self pipe: cmd mode: 'r'.
	(file isNil or: [ file isNull ])
		ifTrue: [ self error: 'Failed to open command pipe' ].
	bytes := ByteArray new writeStream.
	[
		[ (last := self fgetc: file) = -1 ]
			whileFalse: [ bytes nextPut: (last bitAnd: 16rFF) ] ]
		ensure: [ self pipeClose: file ].
	^ [ bytes contents utf8Decoded ]
		on: ZnCharacterEncodingError
		do: [ bytes contents asString ]
]

{ #category : 'process actions' }
LibC >> runCommand: cmd [

	^self system: cmd
]

{ #category : 'api - misc' }
LibC >> system: command [
	^ self ffiCall: #(int system #(char * command))
]

{ #category : 'private - accessing' }
LibC >> unixLibraryName [
	^ 'libc.so.6'
]

{ #category : 'api - pseudo-terminals' }
LibC >> unlockpt: fildes [

	^ self ffiCall: #(int unlockpt(int fildes))
]

{ #category : 'api - processes' }
LibC >> waitpid: pid status: stat_loc options: options [

	^ self ffiCall: #(pid_t waitpid(pid_t pid, int* stat_loc, int options))
]

{ #category : 'private - accessing' }
LibC >> win32LibraryName [
	"While this is not a 'libc' properly, msvcrt has the functions we are defining here"
	^ 'msvcrt.dll'
]

{ #category : 'api - input/output' }
LibC >> write: fildes buffer: buf size: nbyte [

	^ self ffiCall: #(ssize_t write(int fildes, const void* buf, size_t nbyte))
]
