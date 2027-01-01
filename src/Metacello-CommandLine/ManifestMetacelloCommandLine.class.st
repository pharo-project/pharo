"
I load projects from the command line, with the command `metacello install` defined by `ClapMetacello`:

```
pharo Pharo.image metacello install github://owner/project:version/src ProjectName
```

*Depends on*: `Metacello-Core`, to load the projects, `Metacello-MVS`, for the options `--mvs` and `--maxvs`, and `Clap-Core`, for the command.
"
Class {
	#name : 'ManifestMetacelloCommandLine',
	#superclass : 'PackageManifest',
	#category : 'Metacello-CommandLine-Manifest',
	#package : 'Metacello-CommandLine',
	#tag : 'Manifest'
}
