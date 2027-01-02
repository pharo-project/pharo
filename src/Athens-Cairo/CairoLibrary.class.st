"
I provide access to cairo library. 
Since paths and names can be tricky in different versions, I have methods to solve this in any platforms I want cairo to run.
"
Class {
	#name : 'CairoLibrary',
	#superclass : 'FFILibrary',
	#category : 'Athens-Cairo-Library',
	#package : 'Athens-Cairo',
	#tag : 'Library'
}

{ #category : 'accessing - platform' }
CairoLibrary >> macLibraryName [

	^ FFIMacLibraryFinder findAnyLibrary: #('libcairo.2.dylib' 'libcairo.dylib')
]

{ #category : 'accessing - platform' }
CairoLibrary >> unix32LibraryName [

	^ FFIUnix32LibraryFinder findAnyLibrary: #('libcairo.so.2' 'libcairo.so')
]

{ #category : 'accessing - platform' }
CairoLibrary >> unix64LibraryName [

	^ FFIUnix64LibraryFinder findAnyLibrary: #('libcairo.so.2' 'libcairo.so')
]

{ #category : 'versions' }
CairoLibrary >> versionString [
	"Answer the version in a String, such as '1.16.0'.

	See https://www.cairographics.org/manual/cairo-Version-Information.html#cairo-version-string
	"

	^ self ffiCall: #( String cairo_version_string #() )
]

{ #category : 'accessing - platform' }
CairoLibrary >> win32LibraryName [

	^ FFIWindowsLibraryFinder findAnyLibrary: #('libcairo-2.dll')
]
