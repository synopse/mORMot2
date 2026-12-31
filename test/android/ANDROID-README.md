# Android64 native libraries

The FMX test project compiles with Delphi 13 and Android64. It also requires
two native ARM64 files in the repository's `static/arm64-v8a` directory:

| File | Purpose | Source |
| --- | --- | --- |
| `libcrypto.so` | OpenSSL 3.x crypto library packaged in the APK | Build OpenSSL 3.x for Android ARM64 as described in [ANDROID_OPENSSL.md](../../docs/ANDROID_OPENSSL.md). |
| `libssl.so` | OpenSSL 3.x TLS library packaged in the APK | Same OpenSSL build. |

SQLite3 with its encryption is statically linked from the
`static/aarch64-android/sqlite3.o` file of the mORMot 2 static archive.

The `static` directory is ignored by Git. The libraries are not included in
the project commit. Each developer must provide compatible ARM64 binaries
before compiling or packaging `mormot2tests.dproj`. The project uses only
relative paths to these files. Do not place machine-specific SDK paths in the
project file.

## Build and launch

Run `test\android\build.cmd Debug` from the repository root,
then `deploy-run.cmd` for an ADB-connected phone or `run-emulator.cmd` for an
Android Studio AVD. The APK contains ARM64 native code, so the target Android
device must report `arm64-v8a` among its supported ABIs.
