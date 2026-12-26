# Publishing Quicklisp distributions from OCI

In the server startup code, configure one trusted public HTTPS namespace and
a list of packages with exact tags. For example, given a repository at
`registry.example.org/libs/my-lib` with a tag `20240503-8514d8e`, use

```lisp
(ultralisp/oci-source:configure "https://registry.example.org/libs"
                                '(("my-lib" "20240503-8514d8e")))
```

The ordinary scheduler checks these tags every five minutes. Pass an empty
list to disable checks. Configuration and cached release rows live in the
server process. Restarting it requires configuring the source again and
rebuilds the cache. The uploader retains the published archives.

List ASDF build extensions alongside the packages that use them. Order is
irrelevant. When ASDF requests a system while reading a definition, the
worker looks up its primary name in the supplied packages and unpacks its
selected layers in a separate temporary directory. The extension and its
dependencies are available for that build without becoming part of the
consumer archive. Libraries already loaded by the worker keep their versions.
The package should contain a matching primary .asd file
at its root after stripping the archive prefix.

Use only sources you trust. A worker loads the ASDF definitions in each
package. Public GHCR repositories use anonymous pull tokens. Other registries
must allow anonymous HTTPS reads.

The worker uploads each archive before returning its index records over
Gearman. With local storage, the worker and server must share the distribution
directory. With S3, configure the worker for the same bucket and grant it
permission to write archives. Limit that access to the archive prefix because
the worker executes code from the supplied packages.

The worker streams downloads and checksums. It removes its temporary build
directory when the upload finishes or raises an error. A forced process
termination can leave temporary files behind.

A single manifest can have an empty config. Each gzip tar layer must have
one top-level directory and contain only regular files and directories.
For an index, supply one universal manifest and optional platform manifests.
Matching overlays apply in increasing order of specificity, with repeated
layer digests applied once. The selectors are `os`, `architecture`,
`os.version` and the `dev.common-lisp.implementation` annotation.
Custom named overlays are excluded.

The service publishes `oci-sbcl.txt` and `oci-ccl.txt` plus variants for
platforms and implementations discovered in the index, for example
`oci-linux-amd64-sbcl.txt`. Each points to standard versioned Quicklisp
indexes. Archives for an identical package and ordered layer list are shared.

## Offline demo

With the test dependencies and GNU tar available, run these forms from the
project's Qlot environment. The tests create a local OCICL archive, build a
Quickdist release, verify the resulting tarball and metadata, and simulate
three registry polls with a change to an existing tag.

```lisp
(asdf:load-system "ultralisp-test/oci")
(rove:run "ultralisp-test/oci")
```
