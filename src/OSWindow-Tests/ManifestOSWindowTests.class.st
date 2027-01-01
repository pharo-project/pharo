"
I hold the tests of `OSWindow-Core` and `OSWindow-SDL2`. They use the null driver or `OSSDL2DriverMock`, and do not open a real window.
`OSWindowBench` is a benchmark, not a test.
"
Class {
	#name : 'ManifestOSWindowTests',
	#superclass : 'PackageManifest',
	#category : 'OSWindow-Tests-Manifest',
	#package : 'OSWindow-Tests',
	#tag : 'Manifest'
}
