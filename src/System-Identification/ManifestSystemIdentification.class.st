"
I give the user's computer a unique identifier, shared by all its images, with a secret used to hash the names of private code.

## Entry points

`GlobalIdentifier uniqueInstance` answers the identifiers.

## Interactions with other packages

*Depends on*: `STON-Core` for the file that keeps the identifiers in the preferences of the user, and `Fuel-Core` for its former format.

*Used by*: `System-Settings-Core`.
"
Class {
	#name : 'ManifestSystemIdentification',
	#superclass : 'PackageManifest',
	#category : 'System-Identification-Manifest',
	#package : 'System-Identification',
	#tag : 'Manifest'
}
