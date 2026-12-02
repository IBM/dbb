@groovy.transform.BaseScript com.ibm.dbb.groovy.TaskScript baseScript

import com.ibm.dbb.build.*
import com.ibm.dbb.build.report.*
import com.ibm.dbb.build.report.records.*
import groovy.xml.MarkupBuilder
import groovy.json.JsonSlurper
import com.ibm.jzos.ZFile
import java.nio.file.*

/*
 * CreateUCDComponentVersion - zBuilder custom Groovy task
 *
 * Reads the DBB build report produced by the current build, generates a UCD
 * shiplist XML file, and invokes buztool.sh to create a new UCD component version.
 *
 * Required build context variables (set via dbb-build.yaml or dbb-app.yaml):
 *   UCD_BUZTOOL_PATH          - Absolute USS path to buztool.sh
 *   UCD_COMPONENT             - Name of the UCD component to create a version in
 *
 * Optional build context variables:
 *   UCD_VERSION_NAME          - Explicit version name (default: auto-assigned by UCD)
 *   UCD_BUZTOOL_PROPERTY_FILE - Absolute path to buztool property file (replaces -ar, UCD 7.1+)
 *   UCD_ARTIFACT_REPOSITORY   - Absolute path to artifact repository server connection file (deprecated)
 *   UCD_V2_PACKAGE_FORMAT     - Set to "true" to use createzosversion2 / UCD packaging format v2
 *   UCD_CONTAINER_MAPPING     - JSON map of last-level dataset qualifiers to deployType for v2 format
 *                               e.g. {"LOAD":"LOAD","DBRM":"DBRM","JCL":"TEXT"}
 *   UCD_PIPELINE_URL          - URL to the CI pipeline build result (added as component version property)
 *   UCD_PULL_REQUEST_URL      - URL to the pull/merge request (added as component version property)
 *   UCD_GIT_BRANCH            - Git branch name (added as component version property)
 *   UCD_GIT_COMMIT_URL_PREFIX - Git provider commit URL prefix for traceability links
 *   UCD_GIT_TREE_URL_PREFIX   - Git provider tree URL prefix for source traceability links
 *   EXECUTE_BUZTOOL           - Boolean, default true. Set to false to generate the shiplist without invoking buztool.sh
 *
 * See CreateUCDComponentVersion.yaml for a sample variable configuration.
 */

// --- Read required build context variables ------------------------------------

String buztoolPath  = config.getStringVariable("UCD_BUZTOOL_PATH")
String component    = config.getStringVariable("UCD_COMPONENT")

assert buztoolPath : "Missing required build context variable: UCD_BUZTOOL_PATH"
assert component   : "Missing required build context variable: UCD_COMPONENT"

// --- Read optional build context variables ------------------------------------

String versionName          = config.getStringVariable("UCD_VERSION_NAME")
String buztoolPropertyFile  = config.getStringVariable("UCD_BUZTOOL_PROPERTY_FILE")
String artifactRepository   = config.getStringVariable("UCD_ARTIFACT_REPOSITORY")
String pipelineURL          = config.getStringVariable("UCD_PIPELINE_URL")
String pullRequestURL       = config.getStringVariable("UCD_PULL_REQUEST_URL")
String gitBranch            = config.getStringVariable("UCD_GIT_BRANCH")
String gitCommitURLPrefix   = config.getStringVariable("UCD_GIT_COMMIT_URL_PREFIX")
String gitTreeURLPrefix     = config.getStringVariable("UCD_GIT_TREE_URL_PREFIX")
String containerMappingJSON = config.getStringVariable("UCD_CONTAINER_MAPPING")
boolean ucdV2PackageFormat  = "true".equalsIgnoreCase(config.getStringVariable("UCD_V2_PACKAGE_FORMAT"))
// EXECUTE_BUZTOOL is a boolean (true or "true" in yaml), defaults to true. Only an explicit false skips buztool.sh
boolean executeBuztool      = !"false".equalsIgnoreCase(config.getVariable("EXECUTE_BUZTOOL")?.toString())

String workDir = context.getStringVariable("LOGS")
assert workDir : "Missing build context variable: LOGS - cannot write the shiplist"

// --- Collect the build outputs from the build report -------------------------

println "** CreateUCDComponentVersion: Reading build report from context"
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

println "** CreateUCDComponentVersion: Generating UCD shiplist file"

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
            container(getContainerAttributes(dsName, ucdV2PackageFormat, containerMappingJSON)) {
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
                container(getContainerAttributes(dsName, ucdV2PackageFormat, containerMappingJSON)) {
                    resource(name: memberName, type: "PDSMember")
                }
            }
        }
    }
}

if (entryCount == 0) {
    println "** CreateUCDComponentVersion: No deployable outputs found in build report. Skipping."
    return 0
}

def shiplistFile = new File("${workDir}/shiplist.xml")
shiplistFile.text = writer.toString()
println "** CreateUCDComponentVersion: Shiplist written to ${workDir}/shiplist.xml"

// --- Invoke buztool.sh --------------------------------------------------------

def buztoolCmd = ucdV2PackageFormat ? "createzosversion2" : "createzosversion"
def cmd = [buztoolPath, buztoolCmd, "-c", component, "-s", "${workDir}/shiplist.xml", "-o", "${workDir}/buztool.output"]
if (artifactRepository)   { cmd << "-ar";   cmd << artifactRepository }
if (buztoolPropertyFile)  { cmd << "-prop"; cmd << buztoolPropertyFile }
if (versionName)          { cmd << "-v";    cmd << "\"${versionName}\"" }

println "** CreateUCDComponentVersion: buztool command: ${cmd.join(' ')}"

if (!executeBuztool) {
    println "** CreateUCDComponentVersion: EXECUTE_BUZTOOL=false - buztool.sh not invoked."
    return 0
}

StringBuffer stdout = new StringBuffer(); StringBuffer stderr = new StringBuffer()
def proc = cmd.execute()
proc.waitForProcessOutput(stdout, stderr)
println stdout.toString()

def rc = proc.exitValue()
if (rc == 0) {
    println "** CreateUCDComponentVersion: buztool output properties:"
    def outProps = new Properties()
    new File("${workDir}/buztool.output").withInputStream { outProps.load(it) }
    outProps.each { k, v -> println "   $k -> $v" }
} else {
    println "*! CreateUCDComponentVersion: buztool.sh failed (rc=${rc})\n${stderr}"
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

def getContainerAttributes(String ds, boolean v2, String mappingJSON) {
    if (v2) {
        String lastQual = ds.tokenize('.').last()
        String deployType = lastQual
        if (mappingJSON) {
            def mapping = new JsonSlurper().parseText(mappingJSON)
            deployType = mapping[lastQual] ?: lastQual
        }
        return [name: ds, type: "PDS", deployType: deployType]
    }
    return [name: ds, type: "PDS"]
}

def resolveGitHash(String memberName, def buildResultProperties, String sourceFile) {
    if (buildResultProperties == null || sourceFile == null) return ""
    def prop = buildResultProperties.find { it.key.contains(":githash:") && sourceFile.contains(it.key.substring(9)) }
    return prop?.getValue() ?: ""
}
