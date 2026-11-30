# prepareLogs
#  Tars the pipeline log directory (getLogDir) so that the pipeline orchestrator
#  can download it in a subsequent step.
#
#  Preconditions (all provided by the caller, zBuilder.sh):
#    - pipelineBackend.config has been sourced (provides getLogDir, getWorkDirectory,
#      logsDir, and the PGM variable is set by the caller)
#    - Workspace is set (required by getLogDir / getWorkDirectory)
#
#  Behaviour:
#    - If the log directory returned by getLogDir does not exist the function
#      prints a [WARNING] and returns 4. It does NOT call exit.
#    - On a tar failure the function prints a [WARNING] and returns 4.
#    - On success it prints the exact message
#        "$PGM: [INFO] Logs successfully stored at <path>/<logsDir>.tar"
#      which pipeline templates and test/testGenericWrapper.sh grep for.
#    - The caller's working directory is never changed (all cd calls happen in
#      a subshell).
#    - The caller's rc variable is never touched; use the function's return value.
#
#  Maintenance Log
#
#  Date       Who Vers Description
#  ---------- --- ---- --------------------------------------------------------------
#  2026/11/23 DB  1.00 Initial Release - extracted from prepareLogs.sh

prepareLogs() {
    local logDir
    logDir=$(getLogDir)

    # Guard: log directory must exist
    if [ ! -d "${logDir}" ]; then
        echo $PGM": [WARNING] Log directory '${logDir}' was not found. Skipping tar creation. rc=4"
        return 4
    fi

    local plRc=0

    # Run everything that changes the working directory inside a subshell so
    # the caller's $PWD is unaffected.
    (
        cd "${logDir}" || exit 4

        local baseDir
        baseDir=$(basename "$PWD")
        cd ..

        # List directory contents for the build log
        echo $PGM": [INFO] List directory contents"
        CMD="ls -RlTr ${baseDir}"
        echo $PGM": [INFO] ${CMD}"
        ${CMD}
        listRc=$?
        if [ ${listRc} -ne 0 ]; then
            echo $PGM": [WARNING] Directory listing failed. rc=${listRc}"
        fi

        # Package files via tar so they can be downloaded in the next pipeline step
        echo $PGM": [INFO] Create tar file"
        CMD="tar -cf ${baseDir}.tar ${baseDir}"
        echo $PGM": [INFO] ${CMD}"
        ${CMD}
        tarRc=$?
        if [ ${tarRc} -ne 0 ]; then
            echo $PGM": [WARNING] tar command failed. rc=${tarRc}"
            exit 4
        fi

        # Exact message grepped by templates and test/testGenericWrapper.sh
        echo $PGM": [INFO] Logs successfully stored at $PWD/${baseDir}.tar"
    )
    plRc=$?

    return ${plRc}
}
