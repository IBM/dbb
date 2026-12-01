#!/bin/env bash
#
#===================================================================================
# NAME: zBuilder.sh
#
# DESCRIPTION: The purpose of this script is to perform a DBB Build from within
# a Pipeline using the zBuilder framework.
#
#
# SYNTAX: See Help() Section Below
#
# OPTIONS: See Help() Section Below
#
# RETURNS:
#
#    rc         - Return Code
#
# RETURN CODES:
#
#    0          - Successful
#    4          - Warning message(s) issued. See Console messages.
#    8          - Error encountered. See Console messages.
#
# NOTE(S):
#
#   1. Review the pipeline backend configuration file
#      (pipelineBackend.config) which sets general as well as
#      Dependency Based Build values that must be supplied.
#
#   2. This script contains processing logic that is specific to the branch being
#      processed for a pre-defined set of branch names. This processing will
#      determine the following build options values:
#
#        Build lifecycle  - The Lifecycle of build to perform. Refer to zBuilder
#                           documentation and implementation
#
#        HLQ         - High Level data set qualifier used for DBB build output.
#
#      Review the "Build Lifecycle Customization" section in
#      utilities/dbbzBuilderUtils.sh for additional information.
#
#   3. This script supports Dependency Based Build V3 and above.
#
# Maintenance Log
#
# Date       Who Vers  Description
# ---------- --- ----- --------------------------------------------------------------
# 2026/08/04 DB  1.0.0 Initial Release - consolidates dbbBuild.sh and zBuilder.sh
# 2026/11/23 DB  1.1.0 Integrate log preparation (utilities/prepareLogsUtils.sh):
#                      new option -l and config item prepareLogs. Copy zBuilder
#                      logs to the pipeline log directory regardless of build rc.
#===================================================================================
Help() {
    echo $PGM" - Invoke DBB zBuilder ("$PGMVERS")                       "
    echo "                                                              "
    echo "Description: The purpose of this script is to                 "
    echo "invoke the central build framework.                           "
    echo "                                                              "
    echo "Syntax:                                                       "
    echo "                                                              "
    echo "       "$PGM" [Options]                                       "
    echo "                                                              "
    echo "Options:                                                      "
    echo "                                                              "
    echo "       -h                  - Display this Help.               "
    echo "                                                              "
    echo "       -w <workspace>      - Directory Path to a unique       "
    echo "                             working directory                "
    echo "                             Either an absolute path          "
    echo "                             or relative path.                "
    echo "                             If a relative path is provided,  "
    echo "                             buildRootDir and the workspace   "
    echo "                             path are combined                "
    echo "                             Default=None, Required.          "
    echo "                                                              "
    echo "                 Ex: MortgageApplication/main/build-1         "
    echo "                                                              "
    echo "       -a <Application>    - Folder name to the DBB Main      "
    echo "                             Application Source located under "
    echo "                             <Workspace>/<Application>.       "
    echo "                                                              "
    echo "                 Ex: MortgageApplication                      "
    echo "                                                              "
    echo "       -b <Branch>        - Name of the Branch to compute     "
    echo "                            the build dataset qualifier.      "
    echo "                            Default=None, Required.           "
    echo "                                                              "
    echo "                 Ex: main                                     "
    echo "                                                              "
    echo "       -p <PipelineType>  - Type of the pipeline to           "
    echo "                            control if this builds with       "
    echo "                            optimize or test options          "
    echo "                            also impacts computed HLQ         "
    echo "                            Default=build, Required.          "
    echo "                            Accepted values:                  "
    echo "                            *build* -                         "
    echo "                             perform build with TEST options  "
    echo "                            *release* -                       "
    echo "                             perform build with options for   "
    echo "                             performance optimized            "
    echo "                             executables                      "
    echo "                            *preview* -                       "
    echo "                             perform build in                 "
    echo "                             preview mode                     "
    echo "                                                              "
    echo "                 Ex: build                                    "
    echo "                                                              "
    echo "       -q                 - (Optional) dataset qualifier      "
    echo "                             for build datasets               "
    echo "                             to override the configured       "
    echo "                             dataset qualifier in             "
    echo "                             pipelineBackend.config           "
    echo "                 Ex: USER.APP                                 "
    echo "                                                              "
    echo "       -t                 - (Optional) zBuilder build         "
    echo "                             lifecycle override               "
    echo "                                                              "
    echo "                 Ex: -t 'full'                                "
    echo "                                                              "
    echo "       -i <buildId>       - (Optional) Build identifier       "
    echo "                             passed to the zBuilder package   "
    echo "                             task as build context variable   "
    echo "                                                              "
    echo "                 Ex: 20240101.1                               "
    echo "                                                              "
    echo "       -r <releaseId>     - (Optional) Release identifier     "
    echo "                             passed to the zBuilder package   "
    echo "                             task as build context variable   "
    echo "                                                              "
    echo "                 Ex: rel-1.0.0                                "
    echo "                                                              "
    echo "       -u <ArtiRepoUser>   - (Optional) Artifact repository   "
    echo "                             user name to override the        "
    echo "                             configured value in              "
    echo "                             pipelineBackend.config           "
    echo "                                                              "
    echo "                 Ex: myUser                                   "
    echo "                                                              "
    echo "       -s <ArtiRepoPwdFile>- (Optional) Artifact repository   "
    echo "                             password file path to override   "
    echo "                             the configured value in          "
    echo "                             pipelineBackend.config           "
    echo "                                                              "
    echo "                 Ex: /var/pipeline/secrets/artiRepo.password  "
    echo "                                                              "
    echo "       -l                 - (Optional) Prepare the pipeline   "
    echo "                             logs at the end of the script    "
    echo "                             by packaging them into           "
    echo "                             <workspace>/<logsDir>.tar,       "
    echo "                             regardless of the build rc.      "
    echo "                             Overrides prepareLogs=false in   "
    echo "                             pipelineBackend.config           "
    echo "                                                              "
    echo "       -v                 - (Optional) Verbose tracing        "
    echo "                                                              "
    exit 0

}

#
# Configuration file leveraged by the backend scripts
# Either an absolute path or a relative path to the current working directory
SCRIPT_HOME="$(dirname "$0")"
pipelineConfiguration="${SCRIPT_HOME}/pipelineBackend.config"
# Utility scripts
buildUtilities="${SCRIPT_HOME}/utilities/dbbzBuilderUtils.sh"
baselineRefUtilities="${SCRIPT_HOME}/utilities/baselineRefUtils.sh"
prepareLogsUtilities="${SCRIPT_HOME}/utilities/prepareLogsUtils.sh"
fetchBuildDependenciesUtilities="${SCRIPT_HOME}/utilities/fetchBuildDependenciesUtils.sh"

#
# Internal Variables
#set -x                  # Uncomment to enable shell script debug
#export BASH_XTRACEFD=1  # Write set -x trace to file descriptor

PGM=$(basename "$0")
PGMVERS="1.10"
USER=$USER
SYS=$(uname -Ia)

rc=0
ERRMSG=""

# Initialized option variables passed to this script
Workspace=""
App=""
Branch=""
PipelineType=""
HELP=$1

# Local Variables
AppDir=""                  # Derived Application Directory
HLQ=""                     # Derived High Level Qualifier
HLQPrefix=""               # Prefix of HLQ, either specified via the cli option -q or via configuration file
outDir=""                  # Computed output directory to store build protocols
nestedApplicationFolder="" # Flag to understand a nested repository
Lifecycle=""               # Derived zBuilder lifecycle type
userDefinedLifecycle=""    # Flag if the user has provided the lifecycle as argument
baselineRef=""             # baselineReference that is computed by utilities/dbbzBuilderUtils.sh
zBuilderConfigOverrides="" # Override of default build config for zBuilder
zBuilderLogDir=""          # Path where zBuilder will store the logs
buildListFile=""           # Location of the generated zBuilder buildList
buildlistsize=0            # Used to assess if files got built

buildIdentifier=""         # zBuilder package task build identifier (build context variable)
releaseIdentifier=""       # zBuilder package task release identifier (build context variable)

zBuilderPublishArtifactRepositoryUser=""   # Artifact repository user (CLI override via -u)
zBuilderPublishArtitfRepositoryPassword="" # Artifact repository password file (CLI override via -s)

DBBLogger=""
Verbose=""

if [ "$HELP" = "?" ]; then
    Help
fi

# Validate Shell environment
currentShell=$(ps -p $$ | grep bash)
if [ -z "${currentShell}" ]; then
    rc=8
    ERRMSG=$PGM": [ERROR] The scripts are designed to run in bash. You are running a different shell. rc=${rc}. \n. $(ps -p $$)."
    echo $ERRMSG
fi

if [ $rc -eq 0 ]; then
    echo $PGM": [INFO] DBB zBuilder Wrapper. Version="$PGMVERS
fi

# Read and import pipeline configuration
if [ $rc -eq 0 ]; then
    if [ ! -f "${pipelineConfiguration}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] Pipeline Configuration File (${pipelineConfiguration}) was not found. rc="$rc
        echo $ERRMSG
    else
        source $pipelineConfiguration
    fi

    # Read and import build utilities
    if [ ! -f "${buildUtilities}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] DBB-Build internal utilities (${buildUtilities}) was not found. rc="$rc
        echo $ERRMSG
    else
        source $buildUtilities
    fi

    # Read and import baseline reference utilities
    if [ ! -f "${baselineRefUtilities}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] DBB-Build internal utilities (${baselineRefUtilities}) was not found. rc="$rc
        echo $ERRMSG
    else
        source $baselineRefUtilities
    fi

    # Read and import prepare logs utilities
    if [ ! -f "${prepareLogsUtilities}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] DBB-Build internal utilities (${prepareLogsUtilities}) was not found. rc="$rc
        echo $ERRMSG
    else
        source $prepareLogsUtilities
    fi

    # Read and import fetch build dependencies utilities
    if [ ! -f "${fetchBuildDependenciesUtilities}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] DBB-Build internal utilities (${fetchBuildDependenciesUtilities}) was not found. rc="$rc
        echo $ERRMSG
    fi

    #
    # Get Options
    if [ $rc -eq 0 ]; then
        while getopts "h:w:a:b:q:p:t:i:r:u:s:vl" opt; do
            case $opt in
            h)
                Help
                ;;
            w)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] Build Workspace Folder Name is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                Workspace="$argument"
                ;;
            a)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] Application Folder Name is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                App="$argument"
                ;;
            b)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] Branch Name is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                Branch="$argument"
                ;;
            t)
                argument="$OPTARG"
                # stop if the argument is -[a-z]
                check="^-[a-z]"
                if [ -z "$argument" ] || [[ "$argument" =~ $check ]]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] Build Lifecycle/configuration is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                Lifecycle="$argument"
                userDefinedLifecycle=1 # set flag
                ;;
            i)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] The build identifier is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                buildIdentifier="$argument"
                ;;
            r)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] The release identifier is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                releaseIdentifier="$argument"
                ;;
            u)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] The artifact repository user is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                zBuilderPublishArtifactRepositoryUser="$argument"
                ;;
            s)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    ERRMSG=$PGM": [WARNING] The artifact repository password file is required. rc="$rc
                    echo $ERRMSG
                    break
                fi
                zBuilderPublishArtitfRepositoryPassword="$argument"
                ;;
            p)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    INFO=$PGM": [INFO] No Pipeline Type specified. rc="$rc
                    echo $INFO
                    break
                fi
                PipelineType="$argument"
                ;;
            v)
                Verbose=1
                ;;
            l)
                # CLI wins: the config is already sourced, so this overrides prepareLogs from pipelineBackend.config
                prepareLogs=true
                ;;
            q)
                argument="$OPTARG"
                nextchar="$(expr substr $argument 1 1)"
                if [ -z "$argument" ] || [ "$nextchar" = "-" ]; then
                    rc=4
                    INFO=$PGM": [WARNING] Dataset qualifier is required (-q). rc="$rc
                    echo $INFO
                    break
                fi
                HLQPrefix="$argument"
                ;;
            \?)
                Help
                rc=1
                break
                ;;
            :)
                rc=4
                ERRMSG=$PGM": [WARNING] Option -$OPTARG requires an argument. rc="$rc
                echo $ERRMSG
                break
                ;;
            esac
        done
    fi
fi

#
# Validate Options
validateOptions() {

    if [ -z "${Workspace}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] Unique Workspace parameter (-w) is required. rc="$rc
        echo $ERRMSG
    else

        # Compute the outDir parameter
        outDir=$(getLogDir)

        if [ ! -d "$(getWorkDirectory)" ]; then
            rc=8
            ERRMSG=$PGM": [ERROR] Workspace Directory ($(getWorkDirectory)) was not found. rc="$rc
            echo $ERRMSG
        fi

        if [ ! -d "${outDir}" ]; then
            mkdir -p $outDir
            ERRMSG=$PGM": [INFO] Created Pipeline Log directory (${outDir}). rc="$rc
            echo $ERRMSG
        fi
    fi

    if [ -z "${App}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] Application parameter (-a) is required. rc="$rc
        echo $ERRMSG
    else

        AppDir=$(getApplicationDir)

        # Check if application directory contains a nested repository
        if [ -d "${AppDir}/${App}" ]; then
            echo $PGM": [INFO] Detected the application repository (${App}) within the git repository layout structure."
            echo $PGM": [INFO]  Assuming this as the new application location."
            AppDir="${AppDir}/${App}"
            nestedApplicationFolder="true"
        fi

        if [ ! -d "${AppDir}" ]; then
            rc=8
            ERRMSG=$PGM": [ERROR] Application Directory (${AppDir}) was not found. rc="$rc
            echo $ERRMSG
        fi

        # Compute the zBuilder log directory
        zBuilderLogDir="${AppDir}/logs" # zBuilder convention
    fi

    if [ -z "${Branch}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] Branch Name parameter (-b) is required. rc="$rc
        echo $ERRMSG
    fi

    tmp1=$(echo $PipelineType | tr '[:upper:]' '[:lower:]')

    case $tmp1 in
    "build") ;;
    "release") ;;
    "preview") ;;
    *)
        rc=0
        PipelineType="build"
        ERRMSG=$PGM": [INFO] Set default Pipeline Type : ${PipelineType} ."
        echo $ERRMSG
        ;;
    esac

    if [ -z "${dbbMetadataStoreJdbcId}" ]; then
        echo $PGM": [WARNING] Db2 JDBC User not set. It is recommended to use Db2 for the DBB Metadatastore."
    fi

    if [ -z "${dbbMetadataStoreJdbcPwdFile}" ]; then
        echo $PGM": [WARNING] Db2 JDBC Password file not set. It is recommended to use Db2 for the DBB Metadatastore."
    else
        if [ ! -f "${dbbMetadataStoreJdbcPwdFile}" ]; then
            rc=8
            ERRMSG=$PGM": [ERROR] DBB database password file (${dbbMetadataStoreJdbcPwdFile}) was not found. rc="$rc
            echo $ERRMSG
        fi
    fi

    if [ -z "${DBB_BUILD}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] Required environment variable DBB_BUILD is not set. rc="$rc
        echo $ERRMSG
    fi

    if [ ! -d "${DBB_BUILD}" ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] DBB_BUILD environment variable pointing to (${DBB_BUILD}), but cannot be found. rc="$rc
        echo $ERRMSG
    fi

    #
    # Init override file
    #
    zBuilderConfigOverrides=${outDir}/overrides.yaml

    if [ ${LoggerConfig} -eq 1 ]; then
        DBBLogger="-classpath ${AppDir}/application-conf"
    fi

}

# Call validate Options
if [ $rc -eq 0 ]; then
    validateOptions
fi

# Call utilities to compute build Lifecycle based on pipeline
if [ $rc -eq 0 ]; then
    # Note: Error-handling within the utilities
    computeBuildConfiguration
fi

# Validate hlq length
if [ $rc -eq 0 ]; then
    if [ ${#HLQ} -gt 35 ]; then
        rc=8
        ERRMSG=$PGM": [ERROR] High-Level Qualifier (${HLQ}) exceeds maximum length of 35. rc="$rc
        echo $ERRMSG
    fi
fi

# Setup build environment and pull external dependencies if an ApplicationDescriptor is found
if [ $rc -eq 0 ] && [ "$fetchBuildDependencies" == "true" ]; then
    # call utilities script
    . ${fetchBuildDependenciesUtilities}
fi

#
# Echo build configuration
if [ $rc -eq 0 ]; then
    echo $PGM": [INFO] **************************************************************"
    echo $PGM": [INFO] ** Started - DBB Build on HOST/USER: ${SYS}/${USER}"
    echo $PGM": [INFO] **          Workspace:" $(getWorkDirectory)
    echo $PGM": [INFO] **        Application:" ${App}
    echo $PGM": [INFO] **             Branch:" ${Branch}
    echo $PGM": [INFO] **      Pipeline Type:" ${PipelineType}
    echo $PGM": [INFO] **    Build Lifecycle:" ${Lifecycle}
    if [ -f "${zBuilderConfigOverrides}" ]; then
        echo $PGM": [INFO] **    Config Override:" ${zBuilderConfigOverrides}
    fi
    if [ ! -z "${buildIdentifier}" ]; then
        echo $PGM": [INFO] **           Build Id:" ${buildIdentifier}
    fi
    if [ ! -z "${releaseIdentifier}" ]; then
        echo $PGM": [INFO] **         Release Id:" ${releaseIdentifier}
    fi
    echo $PGM": [INFO] **                HLQ:" ${HLQ}
    echo $PGM": [INFO] **             AppDir:" ${AppDir}
    echo $PGM": [INFO] **      zBuilder Path:" ${DBB_BUILD}
    echo $PGM": [INFO] **      zBuilder Logs:" ${zBuilderLogDir}
    echo $PGM": [INFO] **           DBB_HOME:" ${DBB_HOME}
    echo $PGM": [INFO] **      DBB JDBC USER:" ${dbbMetadataStoreJdbcId}
    echo $PGM": [INFO] **  DBB JDBC Pwd File:" ${dbbMetadataStoreJdbcPwdFile}
    if [ ! -z "${dbbMetadataStoreJdbcUrl}" ]; then
        echo $PGM": [INFO] **       DBB JDBC Url:" ${dbbMetadataStoreJdbcUrl}
    fi
    if [ ${LoggerConfig} -eq 1 ]; then
        echo $PGM": [INFO] **         DBB Logger:" ${DBBLogger}
    else
        echo $PGM": [INFO] **         DBB Logger: No"
    fi
    echo $PGM": [INFO] **   Pipeline Log Dir:" ${outDir}
    if [ "${prepareLogs}" = "true" ]; then
        echo $PGM": [INFO] **       Prepare Logs: Yes"
    else
        echo $PGM": [INFO] **       Prepare Logs: No"
    fi
    if [ ! -z "${zBuilderPublishArtifactRepositoryUser}" ]; then
        echo $PGM": [INFO] **  ArtifactRepo User:" ${zBuilderPublishArtifactRepositoryUser}
    fi
    if [ ! -z "${zBuilderPublishArtitfRepositoryPassword}" ]; then
        echo $PGM": [INFO] **   ArtifactRepo Pwd:" ${zBuilderPublishArtitfRepositoryPassword}
    fi
    echo $PGM": [INFO] **************************************************************"
    echo ""
fi

#
# Invoke the DBB Build
if [ $rc -eq 0 ]; then
    echo $PGM": [INFO] Invoking the zBuilder Build Framework."

    # Assemble build command
    cd ${AppDir}
    CMD="$DBB_HOME/bin/dbb build ${Lifecycle} --hlq ${HLQ} --log-encoding UTF-8"
    if [ ! -z "${dbbMetadataStoreJdbcId}" ]; then
        CMD="${CMD} --dbid ${dbbMetadataStoreJdbcId}" # Appending JDBC User Id if defined
    fi
    if [ ! -z "${dbbMetadataStoreJdbcPwdFile}" ]; then
        CMD="${CMD} --dbpf ${dbbMetadataStoreJdbcPwdFile}" # Appending JDBC Password file if defined
    fi
    if [ -f "${zBuilderConfigOverrides}" ]; then
        CMD="${CMD} --config ${zBuilderConfigOverrides}" # Appending Config Override file if created
    fi

    # see https://www.ibm.com/docs/en/adffz/dbb/3.0.x?topic=index-task-publish#cli-authentication-options
    if [ ! -z "${zBuilderPublishArtifactRepositoryUser}" ]; then
        CMD="${CMD} --arid ${zBuilderPublishArtifactRepositoryUser}"
    fi
    if [ ! -z "${zBuilderPublishArtitfRepositoryPassword}" ]; then
        CMD="${CMD} --arpf ${zBuilderPublishArtitfRepositoryPassword}"
    fi

    # See Build context variables via CLI
    # https://www.ibm.com/docs/en/adffz/dbb/3.0.x?topic=index-task-package#build-context-inputs
    if [ ! -z "${buildIdentifier}" ]; then
        CMD="${CMD} --build-id ${buildIdentifier}"
    fi
    if [ ! -z "${releaseIdentifier}" ]; then
        CMD="${CMD} --release-id ${releaseIdentifier}"
    fi

    if [ ! -z "${Verbose}" ]; then
        CMD="${CMD} --verbose"
    fi

    echo $PGM": [INFO] ${CMD}"
    ${CMD}
    rc=$?

    # Copy the zBuilder logs regardless of the build return code
    if [ -d "${zBuilderLogDir}" ] && [ -n "$(ls -A "${zBuilderLogDir}" 2>/dev/null)" ]; then
        cp ${zBuilderLogDir}/* ${outDir}
        ERRMSG=$PGM": [INFO] Copied build logs from ${zBuilderLogDir} to ${outDir}. rc="$rc
        echo $ERRMSG
    fi

    if [ $rc -eq 0 ]; then

        ## Except for the reset mode, check for "nothing to build" condition and throw a warning
        if [ "$Lifecycle" != "reset" ]; then

            # Locate buildList in Build Log Directory within outDir.
            buildListFile="${outDir}/buildList.txt"

            # If "buildList.txt" was found, determine the character count.
            # wc -c will return two values; Character Count and Log File Path.  Parse out the Character Count.
            if [ -f ${buildListFile} ]; then
                set $(wc -c <${buildListFile})
                buildlistsize=$1
            else
                buildlistsize=0
            fi

            if [ $buildlistsize = 0 ]; then
                rc=4
                ERRMSG=$PGM": [WARNING] DBB Build Error. No files on build list. rc="$rc
                echo $ERRMSG
            else
                ERRMSG=$PGM": [INFO] DBB Build Complete. rc="$rc
                echo $ERRMSG
            fi
        else
            ERRMSG=$PGM": [INFO] DBB Reset Complete. rc="$rc
            echo $ERRMSG
        fi
    else
        ERRMSG=$PGM": [ERROR] DBB Build Error. Check Console and Build Log for details. rc="$rc
        echo $ERRMSG
        rc=8
    fi
fi

#
# Prepare the pipeline logs (opt-in via prepareLogs config item or -l), regardless of the build rc.
# The function never exits and its return value is deliberately not assigned to rc,
# so that the exit code of this script is identical with and without the flag.
if [ "${prepareLogs}" = "true" ]; then
    if [ -n "${Workspace}" ]; then
        prepareLogs
    else
        echo $PGM": [WARNING] Prepare Logs skipped, because the workspace (-w) is not set."
    fi
fi

exit $rc
