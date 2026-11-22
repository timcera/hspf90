# HSPF UCI Test Suite

This directory contains CMake tests for all UCI (User Control Input) files in
the HSPF test suite.

## Test Files

The following UCI test files are automatically tested:

- `TEST01.UCI` through `TEST16.UCI` - Various HSPF simulation scenarios

## Running Tests

### Prerequisites

1. Build the HSPF project:
   ```bash
   cd build
   make
   ```

### Basic Test Commands

1. **Run all tests:**
   ```bash
   ctest
   ```

2. **Run a specific test:**
   ```bash
   ctest -R TEST01
   ```

3. **Run tests with verbose output:**
   ```bash
   ctest --verbose
   ```

4. **Run tests with output on failure:**
   ```bash
   ctest --output-on-failure
   ```

### Custom Test Targets

The build system provides several convenient make targets:

1. **Run basic tests (TEST01-TEST05):**
   ```bash
   make test_basic
   ```

2. **Run all UCI tests:**
   ```bash
   make test_all_uci
   ```

3. **Run tests in parallel (4 jobs):**
   ```bash
   make test_parallel
   ```

### Advanced Usage

1. **Run tests matching a pattern:**
   ```bash
   ctest -R "TEST0[1-5]"    # Run TEST01 through TEST05
   ctest -R "TEST1[0-6]"    # Run TEST10 through TEST16
   ```

2. **Run tests with timeout:**
   ```bash
   ctest --timeout 600      # 10 minute timeout
   ```

3. **List all available tests:**
   ```bash
   ctest -N
   ```

## Test Configuration

The test system automatically:
1. **Copies all test files** to `build/tests/test_data/` directory
2. **Includes all supporting data files** (.WDM, .DSS, .P91, .S31, etc.)
3. **Runs tests from the data directory** so HSPF can access all required files

Each test:
- Runs the command: `hspf <TEST_FILE>.UCI`
- Has a 5-minute timeout (300 seconds)
- Uses the `build/tests/test_data/` directory as the working directory
- Has access to all supporting data files (TEST.WDM, TEST1.DSS, TEST2.WDM, etc.)
- Is labeled with "hspf" and "uci" for easy filtering

## Test Results

Tests are considered successful if the HSPF executable:
1. Starts without crashing
2. Processes the UCI file (even if there are data errors)
3. Exits within the timeout period

Note: Tests may show warning messages or data errors in the output, but will
still pass as long as the executable runs successfully.

## Troubleshooting

1. **Test fails with "command not found":**
   - Ensure the HSPF executable is built: `make hspf`
   - Check that the executable exists: `ls build/src/hspf/hspf`

2. **Test times out:**
   - Some UCI files may require longer processing time
   - Increase timeout in `CMakeLists.txt` if needed

3. **All tests fail:**
   - Verify the build completed successfully: `make`
   - Check that test data files exist in the `build/tests/test_data/` directory
   - Reconfigure CMake to ensure files are copied: `cmake ..`

4. **Missing data files error:**
   - Ensure all supporting files (.WDM, .DSS, etc.) are copied to test directory
   - Check the CMake configuration output for file copy status

## Adding New Tests

To add a new UCI test file:

1. Add the UCI file to the `/tests` directory
2. Add the filename to the `UCI_TEST_FILES` list in `CMakeLists.txt`
3. Reconfigure CMake: `cmake ..`
4. Run the new test: `ctest -R <NEW_TEST_NAME>`
