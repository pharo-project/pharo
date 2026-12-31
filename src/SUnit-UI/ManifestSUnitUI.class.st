"
I print the results of the command `test` in the terminal: `VTermTestRunner` with colors, and `CommandLineTestRunner` without them, for the option `--no-xterm`.
I also hold `HDCoverageReport`, which writes a coverage report for a continuous integration server.
Despite my name, I open no window: the graphical tool is `DrTests`.

*Depends on*: `SUnit-Basic-CLI`, which defines the command. It finds my classes by name when I am loaded.
"
Class {
	#name : 'ManifestSUnitUI',
	#superclass : 'PackageManifest',
	#category : 'SUnit-UI-Manifest',
	#package : 'SUnit-UI',
	#tag : 'Manifest'
}
