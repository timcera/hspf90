Title: Building and Installing
Author:
Date:

Download the source code from the Github repository:

```bash
git clone blahblah
```

Navigate to the top-level directory of the source code, and create a build
directory and change to it:

```bash
mkdir build
cd build
```

Run the CMake configuration:

```bash
ccmake ..
```

Press 'c' to configure, and then 'g' to generate the build files. Then run:

```bash
make
make install
```
