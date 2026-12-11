@groovy.transform.BaseScript com.ibm.dbb.groovy.TaskScript baseScript

import com.ibm.dbb.build.*
import com.ibm.dbb.build.report.*
import com.ibm.dbb.build.report.records.*
import groovy.xml.MarkupBuilder
import com.ibm.jzos.ZFile
import java.nio.file.*

/*
 * CreateIDDComponentVersion - zBuilder custom Groovy task
 *
 * Reads the DBB build report produced by the current build, generates an IDD
 * shiplist XML file, and invokes buztool.sh to create a new IDD component version.
 *
 * Required build context variables (set via dbb-build.yaml or dbb-app.yaml):
 *   IDD_BUZTOOL_PATH          - Absolute USS path to buztool.sh
 *   IDD_COMPONENT             - Name of the IDD component to create a version in
 *
 * Optional build context variables:
 *   IDD_VERSION_NAME          - Explicit version name (default: auto-assigned by IDD)
 *   IDD_BUZTOOL_PROPERTY_FILE - Absolute path to the buztool property file (-prop). Required for the v2 package
 *                               format, because it maps each deployType to a copy type, e.g. deploytype.JCL=TEXT
 *   IDD_V2_PACKAGE_FORMAT     - Set to "true" to use createzosversion2 / IDD packaging format v2
 *   IDD_PIPELINE_URL          - URL to the CI pipeline build result (added as component version property)
 *   IDD_PULL_REQUEST_URL      - URL to the pull/merge request (added as component version property)
 *   IDD_GIT_BRANCH            - Git branch name (added as component version property)
 *   IDD_GIT_COMMIT_URL_PREFIX - Git provider commit URL prefix for traceability links
 *   IDD_GIT_TREE_URL_PREFIX   - Git provider tree URL prefix for source traceability links
 *   EXECUTE_BUZTOOL           - Boolean, default true. Set to false to generate the shiplist without invoking buztool.sh
 *
 * See CreateIDDComponentVersion.yaml for a sample variable configuration.
 */

// --- Read required build context variables ------------------------------------

String buztoolPath  = config.getStringVariable("IDD_BUZTOOL_PATH")
String component    = config.getStringVariable("IDD_COMPONENT")

assert buztoolPath : "Missing required build context variable: IDD_BUZTOOL_PATH"
assert component   : "Missing required build context variable: IDD_COMPONENT"

// --- Read optional build context variables ------------------------------------

String versionName          = config.getStringVariable("IDD_VERSION_NAME")
String buztoolPropertyFile  = config.getStringVariable("IDD_BUZTOOL_PROPERTY_FILE")
String pipelineURL          = config.getStringVariable("IDD_PIPELINE_URL")
String pullRequestURL       = config.getStringVariable("IDD_PULL_REQUEST_URL")
String gitBranch            = config.getStringVariable("IDD_GIT_BRANCH")
String gitCommitURLPrefix   = config.getStringVariable("IDD_GIT_COMMIT_URL_PREFIX")
String gitTreeURLPrefix     = config.getStringVariable("IDD_GIT_TREE_URL_PREFIX")
boolean iddV2PackageFormat  = "true".equalsIgnoreCase(config.getStringVariable("IDD_V2_PACKAGE_FORMAT"))
// EXECUTE_BUZTOOL is a boolean (true or "true" in yaml), defaults to true. Only an explicit false skips buztool.sh
boolean executeBuztool      = !"false".equalsIgnoreCase(config.getVariable("EXECUTE_BUZTOOL")?.toString())

String workDir = context.getStringVariable("LOGS")
assert workDir : "Missing build context variable: LOGS - cannot write the shiplist"

// --- Collect the build outputs from the build report -------------------------

println "** CreateIDDComponentVersion: Reading build report from context"
def buildReport = BuildReportFactory.getBuildReport()
def records     = buildReport.getRecords()

// Outputs without deployType, or of type ZUNIT-TESTCASE, are not deployable.
// The filter is applied to the outputs and does not modify the build report.
def isDeployable = { o -> o.deployType != null && o.deployType != 'ZUNIT-TESTCASE' }

// Outputs of the language tasks into PDS members (EXECUTE, COPY_TO_PDS)
def pdsRecords = records.findAll {
    (it.getType() == DefaultRecordFactory.TYPE_EXECUTE || it.getType() == DefaultRecordFactory.TYPE_COPY_TO_PDS) &&
            !it.getOutputs().isEmpty()
}

// Outputs into USS directories (AnyTypeRecord USS_RECORD, attribute "outputs" = [rootDir,file,deployType];...)
def ussRecords = records.findAll { it.getType() == "USS_RECORD" }

// Outputs copied to USS (Transfer task)
def copyToUnixRecords = records.findAll { it.getType() == DefaultRecordFactory.TYPE_COPY_TO_UNIX && it.isOutput() }

// Members deleted by the ProcessDeletedFiles task (AnyTypeRecord DELETE_RECORD)
def deleteRecords = records.findAll { it.getType() == "DELETE_RECORD" }

// --- Generate shiplist XML ----------------------------------------------------

println "** CreateIDDComponentVersion: Generating IDD shiplist file"

def buildResult = records.find { it.getType() == DefaultRecordFactory.TYPE_BUILD_RESULT }
def buildResultRecord = records.find {
    try { it.getType() == DefaultRecordFactory.TYPE_PROPERTIES && it.getId() == "DBB.BuildResultProperties" } catch (Exception e) {}
}
def buildResultProperties = buildResultRecord?.getProperties()

int entryCount = 0          // number of shiplist entries written
Set<String> written = []    // guards against listing the same output twice

def writer = new StringWriter()
writer.write("<?xml version=\"1.0\" encoding=\"CP037\"?>\n")
def xml = new MarkupBuilder(writer)

// Note: do not name local variables like the shiplist elements (container, resource, input, ...),
// because the builder call would resolve to the variable instead of the element.
xml.manifest(type: "MANIFEST_SHIPLIST") {

    if (pipelineURL)   property(name: "ci-pipelineUrl",      value: pipelineURL)
    if (pullRequestURL) property(name: "ci-pullRequestURL",  value: pullRequestURL)
    if (gitBranch)     property(name: "ci-gitBranch",        value: gitBranch)

    if (buildResult != null) property(name: "dbb-buildResultUrl", label: buildResult.getLabel(), value: buildResult.getUrl())
    if (buildResultProperties != null) buildResultProperties.each { property(name: it.key, value: it.value) }

    // PDS members
    pdsRecords.each { rec ->
        rec.getOutputs().findAll(isDeployable).each { output ->
            def (dsName, memberName) = getDatasetAndMember(output.dataset)

            if (!ZFile.exists("//'${output.dataset}'")) {
                println "*! ${output.dataset} does not exist - skipped"
                return
            }
            if (!written.add("${output.dataset}.${output.deployType}")) return

            println "   Shiplist entry: ${output.dataset} deployType=${output.deployType}"
            entryCount++
            def githash = resolveGitHash(memberName, buildResultProperties, rec.getFile())
            container(getContainerAttributes(dsName, iddV2PackageFormat, output.deployType)) {
                resource(name: memberName, type: "PDSMember", deployType: output.deployType) {
                    property(name: "buildcommand", value: rec.getCommand())
                    if (rec.getType() == DefaultRecordFactory.TYPE_EXECUTE)
                        property(name: "buildoptions", value: rec.getOptions())
                    if (githash) {
                        property(name: "githash", value: githash)
                        if (gitCommitURLPrefix) property(name: "git-link-to-commit", value: "${gitCommitURLPrefix}/${githash}")
                    }
                    def inputUrl = (githash && gitTreeURLPrefix) ? "${gitTreeURLPrefix}/${githash}/${rec.getFile()}" : ""
                    inputs(url: inputUrl) {
                        input(name: rec.getFile(), compileType: "Main", url: inputUrl)
                        def depSets = records.findAll {
                            it.getType() == DefaultRecordFactory.TYPE_DEPENDENCY_SET && it.getFile() == rec.getFile()
                        }
                        Set<String> seen = []
                        depSets.each { depSet ->
                            depSet.getAllDependencies().each { dep ->
                                if (dep.isResolved() && !seen.contains(dep.getLname()) && dep.getFile() != rec.getFile()) {
                                    def dUrl = (dep.getFile() && (dep.getCategory() == "COPY" || dep.getCategory() == "SQL INCLUDE") && githash && gitTreeURLPrefix) ?
                                            "${gitTreeURLPrefix}/${githash}/${dep.getFile()}" : ""
                                    input(name: dep.getFile() ?: dep.getLname(), compileType: dep.getCategory(), url: dUrl)
                                    seen.add(dep.getLname())
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    // USS files of USS_RECORD
    ussRecords.each { rec ->
        String ussOutputs = rec.getAttribute("outputs")
        if (!ussOutputs) {
            println "*! USS_RECORD without attribute 'outputs' - skipped"
            return
        }
        ussOutputs.split(';').each { entry ->
            def parts = entry.replaceAll('[\\[\\]]', '').split(',')
            String rootDir = parts[0].trim(); String file = parts[1].trim(); String deployType = parts[2].trim()

            if (!Files.exists(Paths.get("${rootDir}/${file}"))) {
                println "*! ${rootDir}/${file} does not exist - skipped"
                return
            }
            if (!written.add("${rootDir}/${file}.${deployType}")) return

            println "   Shiplist entry: ${rootDir}/${file} deployType=${deployType}"
            entryCount++
            def githash = resolveGitHash(file, buildResultProperties, rec.getAttribute("file"))
            def (dir, relFile) = getDirectoryAndFile(file)
            container(name: dir, rootDir: rootDir, type: "directory") {
                resource(name: relFile, type: "file", deployType: deployType) {
                    property(name: "buildcommand", value: rec.getAttribute("command"))
                    property(name: "label",        value: rec.getAttribute("label"))
                    if (githash) {
                        property(name: "githash", value: githash)
                        if (gitCommitURLPrefix) property(name: "git-link-to-commit", value: "${gitCommitURLPrefix}/${githash}")
                    }
                    def inputUrl = (githash && gitTreeURLPrefix) ? "${gitTreeURLPrefix}/${githash}/${rec.getAttribute("file")}" : ""
                    inputs(url: inputUrl) { input(name: rec.getAttribute("file"), compileType: "Main", url: inputUrl) }
                }
            }
        }
    }

    // USS files of COPY_TO_UNIX
    copyToUnixRecords.each { rec ->
        String deployType = rec.getDeployType()
        if (!deployType || deployType == 'ZUNIT-TESTCASE') return

        String targetPath = rec.getTargetPath()
        def targetFile = Paths.get(targetPath)
        if (!Files.exists(targetFile)) {
            println "*! ${targetPath} does not exist - skipped"
            return
        }
        if (!written.add("${targetPath}.${deployType}")) return

        println "   Shiplist entry: ${targetPath} deployType=${deployType}"
        entryCount++
        def githash = resolveGitHash(targetFile.getFileName().toString(), buildResultProperties, rec.getSourcePath())
        container(name: targetFile.getParent().toString(), rootDir: targetFile.getParent().toString(), type: "directory") {
            resource(name: targetFile.getFileName().toString(), type: "file", deployType: deployType) {
                if (githash) {
                    property(name: "githash", value: githash)
                    if (gitCommitURLPrefix) property(name: "git-link-to-commit", value: "${gitCommitURLPrefix}/${githash}")
                }
                def inputUrl = (githash && gitTreeURLPrefix) ? "${gitTreeURLPrefix}/${githash}/${rec.getSourcePath()}" : ""
                inputs(url: inputUrl) { input(name: rec.getSourcePath(), compileType: "Main", url: inputUrl) }
            }
        }
    }

    // Deleted PDS members
    deleteRecords.each { rec ->
        rec.getAttributeAsList("deletedBuildOutputs").each { deletedOutput ->
            String cleansed = ((String) deletedOutput).replace('"', '')
            if (!written.add("${cleansed}.DELETE")) return

            println "   Shiplist delete entry: ${cleansed}"
            entryCount++
            def (dsName, memberName) = getDatasetAndMember(cleansed)
            deleted {
                // a delete record has no deployType, the last qualifier of the dataset is used (e.g. LOAD, DBRM)
                container(getContainerAttributes(dsName, iddV2PackageFormat, dsName.tokenize('.').last())) {
                    resource(name: memberName, type: "PDSMember")
                }
            }
        }
    }
}

if (entryCount == 0) {
    println "** CreateIDDComponentVersion: No deployable outputs found in build report. Skipping."
    return 0
}

def shiplistFile = new File("${workDir}/shiplist.xml")
shiplistFile.text = writer.toString()
println "** CreateIDDComponentVersion: Shiplist written to ${workDir}/shiplist.xml"

// --- Invoke buztool.sh --------------------------------------------------------

def buztoolCmd = iddV2PackageFormat ? "createzosversion2" : "createzosversion"
def cmd = [buztoolPath, buztoolCmd, "-c", component, "-s", "${workDir}/shiplist.xml", "-o", "${workDir}/buztool.output"]
if (buztoolPropertyFile)  { cmd << "-prop"; cmd << buztoolPropertyFile }
if (versionName)          { cmd << "-v";    cmd << "\"${versionName}\"" }

println "** CreateIDDComponentVersion: buztool command: ${cmd.join(' ')}"

if (!executeBuztool) {
    println "** CreateIDDComponentVersion: EXECUTE_BUZTOOL=false - buztool.sh not invoked."
    return 0
}

// The v2 package format needs the deployType to copyType mapping (deploytype.<TYPE>=EXEC|BINARY|TEXT) of the property file
assert !iddV2PackageFormat || buztoolPropertyFile : "Missing build context variable IDD_BUZTOOL_PROPERTY_FILE, required for IDD_V2_PACKAGE_FORMAT=true"

StringBuffer stdout = new StringBuffer(); StringBuffer stderr = new StringBuffer()
def proc = cmd.execute()
proc.waitForProcessOutput(stdout, stderr)
println stdout.toString()

def rc = proc.exitValue()
if (rc == 0) {
    println "** CreateIDDComponentVersion: buztool output properties:"
    def outProps = new Properties()
    new File("${workDir}/buztool.output").withInputStream { outProps.load(it) }
    outProps.each { k, v -> println "   $k -> $v" }
} else {
    println "*! CreateIDDComponentVersion: buztool.sh failed (rc=${rc})\n${stderr}"
}
return rc

// --- Helper methods -----------------------------------------------------------

def getDatasetAndMember(String fullname) {
    def elements = fullname.split("[\\(\\)]")
    return [elements[0], elements.size() > 1 ? elements[1] : ""]
}

def getDirectoryAndFile(String fullname) {
    def p = Paths.get(fullname)
    return [p.getParent()?.toString() ?: ".", p.getFileName().toString()]
}

// The container of the v2 package format needs a deployType. Its copy type (EXEC, BINARY, TEXT)
// is defined by the buztool property file (-prop), not by this task.
def getContainerAttributes(String ds, boolean v2, String deployType) {
    return v2 ? [name: ds, type: "PDS", deployType: deployType] : [name: ds, type: "PDS"]
}

def resolveGitHash(String memberName, def buildResultProperties, String sourceFile) {
    if (buildResultProperties == null || sourceFile == null) return ""
    def prop = buildResultProperties.find { it.key.contains(":githash:") && sourceFile.contains(it.key.substring(9)) }
    return prop?.getValue() ?: ""
}
