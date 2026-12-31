"
I hold the Monticello repositories that are on the network: HTTP and FTP servers, SmalltalkHub, SqueakSource, and projects of GitHub, GitLab and Bitbucket.

## Entry points

- `MCHttpRepository` is a folder of `.mcz` files on a web server.
- `MCGitHubRepository`, `MCGitlabRepository` and `MCBitbucketRepository` download an archive of a git project at a version. They do not use git.
- `MCServerRegistry` keeps the user and the password of each server. `MCCredentialsRequest` is signaled to ask them.

## Interactions with other packages

*Depends on*:
- `Monticello`, for the repositories and the cache.
- `Zinc-HTTP`, for the downloads, and `Network-Protocols`, for FTP.
- `Metacello-Core`: my repositories are created from the descriptions of its scripts. It uses me too.

*Used by*: `Metacello-Core` and Iceberg.

## Extension points

`MCGitBasedNetworkRepository` is subclassed for another site that serves archives of git projects, and `MCPrivateHostableRepository` when the site can also be hosted by the user.
"
Class {
	#name : 'ManifestMonticelloRemoteRepositories',
	#superclass : 'PackageManifest',
	#category : 'MonticelloRemoteRepositories-Manifest',
	#package : 'MonticelloRemoteRepositories',
	#tag : 'Manifest'
}
