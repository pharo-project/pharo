"
I hold Metacello, which loads a project and the projects it needs. Each project says in a baseline, a subclass of `BaselineOf`, what its packages, its groups and its dependencies are.

## Entry points

```smalltalk
Metacello new
	repository: 'github://SeasideSt/Seaside:v3.4.6/repository';
	baseline: 'Seaside3';
	load
```

- `Metacello` is the API of the scripts: `load`, `record`, `fetch`, `list`, `lock` and `get` are its commands. Its class comment is the user guide.
- `BaselineOf` is the superclass of the baselines.
- `MetacelloProjectRegistry` knows the projects loaded in the image.

## How a load goes

Each step is a subclass of `MetacelloTarget`, whose class comment gives the details:

1. A `MetacelloResolver` chooses the version of each project and answers a `MetacelloResolution`.
2. The packages to load are recorded as directives, in order.
3. The packages are fetched, then loaded.

## Interactions with other packages

*Depends on*: `Monticello`, for the repositories and to load the packages, and `MonticelloRemoteRepositories`, for the remote ones.

*Used by*: all the baselines, and `Iceberg`, which replaces my download of the git repositories.

## Extension points

- `MetacelloResolver` is subclassed to choose the versions another way. `Metacello-MVS` does it. The default is `MetacelloInteractiveResolver`.
- `MetacelloPlatform` is subclassed to create the repositories another way, as Iceberg does.
"
Class {
	#name : 'ManifestMetacelloCore',
	#superclass : 'PackageManifest',
	#category : 'Metacello-Core-Manifest',
	#package : 'Metacello-Core',
	#tag : 'Manifest'
}
