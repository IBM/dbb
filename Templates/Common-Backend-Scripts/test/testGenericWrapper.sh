#!/usr/bin/env bash
#
#===================================================================================
# NAME: testGenericWrapper.sh
#
# DESCRIPTION: This script builds the MortgageApplication sample, which is part of
#              this repository (zBuilder/MortgageApplication), with zBuilder.sh and
#              the zBuilder sample configuration (zBuilder/build).
#              It runs directly on z/OS UNIX System Services, from a clone of this
#              repository. No Zowe CLI or ssh session is used.
#              The application is not cloned from a different repository, and no
#              package is uploaded to or downloaded from an artifact repository.
#
#              Test scenarios:
#              - testMortgageApplication-Main-Bld-Build-0
#                  full build
#              - testMortgageApplication-Main-Pkg-Build-1
#                  full build creating a local package tar (zBuilder lifecycle
#                  'package'), followed by wazideploy-generate.sh using the local tar
#                  file as package input
#
# SYNTAX: export PIPELINE_WORKSPACE=<existing directory>
#         bash testGenericWrapper.sh
#         Do not source the script (. testGenericWrapper.sh), because the location
#         of the clone is derived from $0.
#
# RETURN CODES:
#   0 - Build passed
#   4 - Warning, for instance no files were built
#   8+ - Build or setup failed
#
# NOTE(S):
# - The location of this script within the clone is used to temporarily set
#   (for the duration of this script only) the environment variables:
#   . PIPELINE_SCRIPTS   - <clone>/Templates/Common-Backend-Scripts, added to PATH
#   . DBB_BUILD          - <clone>/zBuilder/build
#   The environment variables DBB_HOME and PIPELINE_WORKSPACE must be set already,
#   and the dbb command must be available in the PATH.
#   . PIPELINE_WORKSPACE - existing UNIX System Services directory used as build root
#                          directory, which is buildRootDir in pipelineBackend.config
#
# - The application directory <clone>/zBuilder/MortgageApplication is linked into the
#   build workspace $PIPELINE_WORKSPACE/<uniqueWorkspaceId>/MortgageApplication, because
#   zBuilder.sh expects the application below the workspace. zBuilder writes its logs
#   to the logs folder of the application (ignored by git), and zBuilder.sh copies
#   them to <workspace>/logs.
#
# CONFIGURATION:
# - See user
#
# MAINTENANCE LOG:
#
# Date       Who Vers  Description
# ---------- --- ----- --------------------------------------------------------------
# 2023/07/27 DN  1.0.0 Initial release of the test script
# 2026/11/23 DB  1.1.0 Switch build step to zBuilder.sh with -l and remove standalone
#                      prepareLogs.sh invocation
# 2026/12/01 DB  1.2.0 Update testMortgageApplication-Main-Bld-Build-0 for zBuilder.sh:
#                      the build type override is now a zBuilder lifecycle (-t full)
#                      instead of the zAppBuild option --fullBuild.
#                      Other test scenarios still need to be migrated, because
#                      packageBuildOutputs.sh is embedded in zBuilder.sh.
# 2026/12/01 DB  1.3.0 Run natively on z/OS UNIX System Services: remove Zowe and ssh
#                      invocation, and derive PIPELINE_SCRIPTS, PATH and DBB_BUILD
#                      from the location of this script.
# 2026/12/01 DB  2.0.0 Only build zBuilder/MortgageApplication of this repository
#                      with the zBuilder sample in zBuilder/build. Remove cloning of
#                      the MortgageApplication, packaging, deployment, prepare logs
#                      and workspace cleanup steps. The build root directory is taken
#                      from the environment variable PIPELINE_WORKSPACE, which must
#                      point to an existing directory.
# 2026/12/01 DB  2.1.0 Each test scenario computes its own unique workspace id from a
#                      counter and a timestamp (setUniqueWorkspaceId), instead of a
#                      static id. Existing workspaces are no longer removed.
# 2026/12/01 DB  2.2.0 Add testMortgageApplication-Main-Pkg-Build-1, which runs
#                      zBuilder.sh (lifecycle 'package') and wazideploy-generate.sh
#                      with the local package tar, without the artifact repository.
# 2026/12/01 DB  2.2.1 Locate the package tar in <workspace>/logs/packages/deployment
#                      by build identifier.
#====================================================================================

#====================================================================================
## script configuration
#====================================================================================
# Verbose logging of zBuilder.sh, set to "-v" to enable
verbose=""

#====================================================================================
## script configuration - end
#====================================================================================

# local variables
PGM=$(basename "$0")
application="MortgageApplication"
branch=""              # set by the test scenario, used to compute the HLQ
pipelineType=""        # set by the test scenario - either build or release
buildTypeOverride=""   # set by the test scenario - zBuilder lifecycle (see dbb-build.yaml)
uniqueWorkspaceId=""   # set by the test scenario - workspace below PIPELINE_WORKSPACE
buildIdentifier=""     # set by the test scenario - optional build identifier (zBuilder.sh -i)
packageTar=""          # set by findPackageTar - local package tar created by the build
testCounter=0          # counter of the executed test scenarios
testSummary=""         # String to collect the overall test summary
rc=0                   # Internal RC

if [ -z "${PIPELINE_WORKSPACE}" ]; then
    rc=12
    ERRMSG=$PGM": [ERROR] Environment variable PIPELINE_WORKSPACE is not set. Exiting. rc="$rc
    echo $ERRMSG
    exit $rc
fi

if [ ! -d "${PIPELINE_WORKSPACE}" ]; then
    rc=12
    ERRMSG=$PGM": [ERROR] Directory ${PIPELINE_WORKSPACE} (PIPELINE_WORKSPACE) does not exist. Exiting. rc="$rc
    echo $ERRMSG
    exit $rc
fi

if [ -z "${DBB_HOME}" ]; then
    rc=12
    ERRMSG=$PGM": [ERROR] Environment variable DBB_HOME is not set. Exiting. rc="$rc
    echo $ERRMSG
    exit $rc
fi

# Determine the location of this script within the clone, and derive the paths of
# the Common Backend Scripts, zBuilder and the application (<clone>/Templates/Common-Backend-Scripts/test)
testScriptDir="$(cd "$(dirname "$0")" && pwd)"
cloneRootDir="$(cd "${testScriptDir}/../../.." && pwd)"
applicationSourceDir="${cloneRootDir}/zBuilder/${application}"

# Temporarily activate the Common Backend Scripts and zBuilder (valid for this script and its children only)
export PIPELINE_SCRIPTS="${cloneRootDir}/Templates/Common-Backend-Scripts"
export PATH="${PIPELINE_SCRIPTS}:${DBB_HOME}/bin:${PATH}"
export DBB_BUILD="${cloneRootDir}/zBuilder/build"

if [ ! -f "${PIPELINE_SCRIPTS}/zBuilder.sh" ]; then
    rc=12
    ERRMSG=$PGM": [ERROR] zBuilder.sh not found in ${PIPELINE_SCRIPTS}. Is the test script located in a clone of this repository? Exiting. rc="$rc
    echo $ERRMSG
    exit $rc
fi

if [ ! -d "${DBB_BUILD}" ]; then
    rc=12
    ERRMSG=$PGM": [ERROR] zBuilder directory ${DBB_BUILD} not found. Exiting. rc="$rc
    echo $ERRMSG
    exit $rc
fi

if [ ! -d "${applicationSourceDir}" ]; then
    rc=12
    ERRMSG=$PGM": [ERROR] Application directory ${applicationSourceDir} not found. Exiting. rc="$rc
    echo $ERRMSG
    exit $rc
fi

echo "$PGM: [INFO] Running test script on z/OS UNIX System Services."
echo "$PGM: [INFO]   PIPELINE_SCRIPTS=${PIPELINE_SCRIPTS}"
echo "$PGM: [INFO]   DBB_BUILD=${DBB_BUILD}"
echo "$PGM: [INFO]   PIPELINE_WORKSPACE=${PIPELINE_WORKSPACE}"
echo "$PGM: [INFO]   Application=${applicationSourceDir}"

# Function that runs the commands
submitCmd() {
    echo "$PGM: [COMMAND] ${cmdStr}"
    eval "${cmdStr}"
}

# Computes a unique workspace id of a test scenario, based on a counter and a timestamp
# e.g. MortApp/main/build-1-20261201-134015
# Requires: branch
setUniqueWorkspaceId() {
    testCounter=$((testCounter + 1))
    uniqueWorkspaceId="MortApp/${branch}/build-${testCounter}-$(date +"%Y%m%d-%H%M%S")"
}

# Creates the build workspace and links the application of this repository into it
prepareWorkspace() {

    echo "$PGM: [INFO] Create workspace folder $PIPELINE_WORKSPACE/$uniqueWorkspaceId."

    cmdStr="mkdir -p $PIPELINE_WORKSPACE/$uniqueWorkspaceId"
    submitCmd
    rc=$?

    if [ $rc -eq 0 ]; then
        cmdStr="ln -s ${applicationSourceDir} $PIPELINE_WORKSPACE/$uniqueWorkspaceId/${application}"
        submitCmd
        rc=$?
    fi

    return $rc
}

# Invoke the build
runDBBBuild() {
    cmdStr="zBuilder.sh -w $PIPELINE_WORKSPACE/$uniqueWorkspaceId -a ${application} -b $branch -p ${pipelineType} -t '${buildTypeOverride}' $verbose"
    if [ ! -z "${buildIdentifier}" ]; then
        cmdStr="${cmdStr} -i ${buildIdentifier}"
    fi
    submitCmd
}

# Locates the local package tar created by the zBuilder Package task.
# zBuilder.sh copies the zBuilder logs, including the package, to <workspace>/logs
# e.g. <workspace>/logs/packages/deployment/MortgageApplication-main-<buildIdentifier>-deploy.tar
# The application folder is a link to the clone, whose logs folder keeps the packages of
# previous runs. Therefore the tar file is selected by the build identifier of this run.
# Requires: buildIdentifier
# Sets: packageTar
findPackageTar() {
    packageTar=""
    logsDir="$PIPELINE_WORKSPACE/$uniqueWorkspaceId/logs"

    packageTar=$(find "${logsDir}/packages/deployment" -name "*${buildIdentifier}*.tar" 2>/dev/null | head -1)

    if [ -z "${packageTar}" ]; then
        echo "$PGM: [ERROR] No package tar file for build identifier ${buildIdentifier} found in ${logsDir}/packages/deployment. rc=8"
        return 8
    fi

    echo "$PGM: [INFO] Found local package tar file ${packageTar}."
    return 0
}

# Invoke wazideploy-generate.sh with the local package tar as input.
# The build identifier (-I) and pipeline type (-P) are deliberately not passed,
# so that wazideploy-generate.sh does not compute the package url in the artifact repository.
runWaziDeployGenerate() {
    cmdStr="mkdir -p $PIPELINE_WORKSPACE/$uniqueWorkspaceId/deployPkgDir"
    submitCmd

    cmdStr="wazideploy-generate.sh -w $PIPELINE_WORKSPACE/$uniqueWorkspaceId -a ${application} -i ${packageTar} -o applicationArchive.tar"
    submitCmd
}

#====================================================================================
# Test scenario
#====================================================================================

testMortgageApplication-Main-Bld-Build-0() {
    echo "$PGM: [TEST] Executing test scenario testMortgageApplication-Main-Bld-Build-0."
    # test configuration
    branch="main"
    pipelineType="build"
    buildTypeOverride="full" # zBuilder lifecycle 'full' (see dbb-build.yaml)
    setUniqueWorkspaceId

    echo "Prepare Workspace"
    echo "-------------"
    prepareWorkspace
    rc=$?
    echo "rc=$rc"

    if [ $rc -eq 0 ]; then
        echo "Perform Build"
        echo "-------------"
        runDBBBuild
        rc=$?
        echo "rc=$rc"
    fi
}

testMortgageApplication-Main-Pkg-Build-1() {
    echo "$PGM: [TEST] Executing test scenario testMortgageApplication-Main-Pkg-Build-1."
    # test configuration
    branch="main"
    pipelineType="build"
    buildTypeOverride="package" # zBuilder lifecycle 'package', local package tar without publishing (see dbb-build.yaml)
    setUniqueWorkspaceId
    buildIdentifier="${uniqueWorkspaceId##*/build-}" # counter and timestamp

    echo "Prepare Workspace"
    echo "-------------"
    prepareWorkspace
    rc=$?
    echo "rc=$rc"

    if [ $rc -eq 0 ]; then
        echo "Perform Build"
        echo "-------------"
        runDBBBuild
        rc=$?
        echo "rc=$rc"
    fi

    if [ $rc -eq 0 ]; then
        echo "Locate local package tar"
        echo "-------------"
        findPackageTar
        rc=$?
        echo "rc=$rc"
    fi

    if [ $rc -eq 0 ]; then
        echo "Generate Deployment Plan"
        echo "-------------"
        runWaziDeployGenerate
        rc=$?
        echo "rc=$rc"
    fi

    # reset
    buildIdentifier=""
}

# Runs a test scenario and adds the result to the test summary
# $1 - name of the test scenario function
runTest() {
    $1
    if [ $rc -eq 0 ]; then
        testSummary="${testSummary} $1 \t passed , rc=$rc\n"
    else
        testSummary="${testSummary} $1 \t failed , rc=$rc\n"
    fi
}

#====================================================================================
# Execution of the test scenarios, stops after the first failed scenario
#====================================================================================

if [ $rc -eq 0 ]; then
    runTest testMortgageApplication-Main-Bld-Build-0
fi

if [ $rc -eq 0 ]; then
    runTest testMortgageApplication-Main-Pkg-Build-1
fi

# print test summary
printf "Test Summary\n"
printf "============\n"
printf "$testSummary"

exit $rc
