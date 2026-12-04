-- "model://joopringelberg.nl#ncr77pkxia"
domain model://joopringelberg.nl#RepositoryTools@1.0
  use sys for model://perspectives.domains#System
  use mm for model://joopringelberg.nl#RepositoryTools
  use sensor for model://perspectives.domains#Sensor
  use cdb for model://perspectives.domains#Couchdb
  use cm for model://perspectives.domains#CouchdbManagement
  use p for model://perspectives.domains#Parsing
  use hyp for model://perspectives.domains#HyperContext
  use bs for model://perspectives.domains#BrokerServices
  use util for model://perspectives.domains#Utilities

  -------------------------------------------------------------------------------
  ---- SETTING UP
  -------------------------------------------------------------------------------
  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer
        letA
          -- This is to add an entry to the Start Contexts in System.
          app <- create context TestApp
          start <- create role StartContexts in sys:MySystem
        in
          -- Being a RootContext, too, Installer can fill a new instance
          -- of StartContexts with it.
          bind_ app >> extern to start
          Name = "Repository Tools Library" for start
          IsSystemModel = true for start

  on exit
    do for sys:PerspectivesSystem$Installer
      letA
        indexedcontext <- filter sys:MySystem >> IndexedContexts with filledBy (mm:RepositoryToolsApp >> extern)
        startcontext <- filter sys:MySystem >> StartContexts with filledBy (mm:RepositoryToolsApp >> extern)
      in
        remove role startcontext

  aspect user sys:PerspectivesSystem$Installer
  
  -------------------------------------------------------------------------------
  ---- INDEXED CONTEXT
  -------------------------------------------------------------------------------
  case TestApp
    indexed mm:RepositoryToolsApp
    aspect sys:RootContext
    external
      property CouchdbServerAdminName (String)
      property CouchdbServerAdminPassword (String)
    
    user Manager = me
      perspective on Tests
        only (CreateAndFill, RemoveContext)
      perspective on Tests >> binding >> context >> Tester
        only (Create, Fill)
      perspective on extern
        props (CouchdbServerAdminName, CouchdbServerAdminPassword) verbs (SetPropertyValue)
          
    -- To execute any test, run the action RunTest in the first PDR.
    -- To check if a test has succeeded, retrieve the value of TestSucceeded in the second PDR.
    context Tests (relational) filledBy Test

    user BespokeDatabaseOwner filledBy cm:BespokeDatabase$Owner


  case Test
    -- The automatic actions are contextualised in their specialisations,
    -- meaning that specialisation of Tester is created.
    state NoTester = not exists Tester
      on entry
        do for Initializer
          bind me to Tester

    external
      property TestName (String)
      property TestSucceeded (Boolean)

    
    user Initializer = me
      perspective on Tester
        only (Create, Fill)

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      perspective on extern
        props (TestName, TestSucceeded) verbs (SetPropertyValue, Consult)

  ------------------------------------------------------------------------------
  ---- CLEANUP
  ---- Remove the databases created on the previous run.
  ------------------------------------------------------------------------------
  case Cleanup
    aspect mm:Test

    external
      property Finished (Boolean)
      state Success = Finished
        on entry
          do for Tester
            TestSucceeded = true

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      aspect mm:Test$Tester
      perspective on extern
        props (Finished) verbs (SetPropertyValue, Consult)
      
      action RunTest
        letA
          url <- "https://perspectives.domains/"
          adminName <- mm:RepositoryToolsApp >> extern >> CouchdbServerAdminName orElse "alice"
          adminPassword <- mm:RepositoryToolsApp >> extern >> CouchdbServerAdminPassword orElse "alice"
        in
          -- Give Tester credentials.
          callEffect cdb:AddCredentials( url, adminName, adminPassword )
          -- Remove cw_servers_and_repositories
          callEffect cdb:DeleteCouchdbDatabase( url, "cw_servers_and_repositories" )
          -- Remove cw_perspectives_domains
          callEffect cdb:DeleteCouchdbDatabase( url, "cw_perspectives_domains" )
          -- Remove models_perspectives_domains
          callEffect cdb:DeleteCouchdbDatabase( url, "models_perspectives_domains" )
          callEffect cdb:DeleteCouchdbDatabase( url, "cw_joopringelberg_nl" )
          callEffect cdb:DeleteCouchdbDatabase( url, "models_joopringelberg_nl" )
          -- Remove the Bespoke database of Big Bang.
          callEffect cdb:DeleteCouchdbDatabase( url, "cw_bigbangsdatabase" )
          TestName = "Cleanup - remove the databases created on the previous run." for extern
          Finished = true for extern

  ------------------------------------------------------------------------------
  ---- MANAGECOUCHDB
  ---- 1. Create a CouchdbServer
  ------------------------------------------------------------------------------
  action RegisterPerspectivesServer(adminname: String, adminpassword: String)
    for cm:CouchdbManagementApp$Manager
    in cm:CouchdbManagementApp
    letA
      server <- create role CouchdbServers
    in
      Url = "https://perspectives.domains/" for server

      once settled
        CouchdbServers$CouchdbPort = "5987" for server
        AdminUserName = adminname for server
        AdminPassword = adminpassword for server

      once settled
        Name = "Perspectives Server" for server

  case ManageCouchdb
    aspect mm:Test

    context CouchdbApp filledBy cm:CouchdbManagementApp

    state TesterExists = exists Tester
      on entry
        do for Tester
          letA
            adminName <- mm:RepositoryToolsApp >> extern >> CouchdbServerAdminName orElse "alice"
            adminPassword <- mm:RepositoryToolsApp >> extern >> CouchdbServerAdminPassword orElse "alice"
          in
            callEffect cdb:AddCredentials( "https://perspectives.domains/", adminName, adminPassword )
            callEffect cdb:AddCredentials( "https://joopringelberg.nl/", adminName, adminPassword )

    external
      state Success = (exists context >> CouchdbApp >> binding >> context >> CouchdbServers) and
        (exists context >> CouchdbApp >> binding >> context >> CouchdbServers >> binding >> context >> Admin)

        on entry
          do for Tester
            TestSucceeded = true

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      aspect mm:Test$Tester
      perspective on extern

      perspective on CouchdbApp
        only (CreateAndFill)
      
      action RunTest
        letA
          app <- cm:MyCouchdbApp
          adminname <- mm:RepositoryToolsApp >> extern >> CouchdbServerAdminName orElse "alice"
          adminpassword <- mm:RepositoryToolsApp >> extern >> CouchdbServerAdminPassword orElse "alice"
        in
          bind app >> extern to CouchdbApp
          TestName = "ManageCouchdb - create a server registration." for extern
          runContextAction mm:RegisterPerspectivesServer(adminname, adminpassword) for cm:CouchdbManagementApp$Manager in app

  ------------------------------------------------------------------------------
  ---- CREATE REPOSITORY PERSPECTIVES.DOMAINS
  ---- 1. Create a repository role.
  ---- 2. Set the NameSpace property to "perspectives.domains"
  ---- 3. Set the AdminEndorses property to true.
  ---- Notice that the Repository will be identified by its NameSpace property, where dots are replaced by underscores.
  ---- So this case produces repository perspectives_domains, identified by pub:https://perspectives.domains/cw_servers_and_repositories/#perspectives_domains
  ------------------------------------------------------------------------------
  action InitialisePerspectivesRepository
    for cm:CouchdbServer$Admin
    in cm:CouchdbServer
    letA
      repo <- create role Repositories
    in
      NameSpace = "perspectives.domains" for repo
      AdminEndorses = true for repo
  
  case CreatePerspectivesDomainsRepository
    aspect mm:Test

    context Server filledBy cm:CouchdbServer

    external
      state Success =
          letE 
            couchdbserver <- context >> Server >> binding >> context
            repo <- filter couchdbserver >> Repositories >> binding with NameSpace == "perspectives.domains"
          in
            (exists couchdbserver >> Admin) and (exists repo) and (exists repo >> context >> Admin)
        
        on entry
          do for Tester
            TestSucceeded = true

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      aspect mm:Test$Tester
      perspective on extern

      perspective on Server
        only (CreateAndFill)

      action RunTest
        letA
          server <- cm:MyCouchdbApp >> CouchdbServers >> binding >> context >>= first
        in
          bind server >> extern to Server
          TestName = "CreatePerspectivesDomainsRepository - create the repository perspectives.domains." for extern
          runContextAction mm:InitialisePerspectivesRepository for cm:CouchdbServer$Admin in server      

  ------------------------------------------------------------------------------
  ---- CREATE REPOSITORY JOOPRINGELBERG.NL
  ---- 1. Create a repository role.
  ---- 2. Set the NameSpace property to "joopringelberg.nl"
  ---- 3. Set the AdminEndorses property to true.
  ---- Notice that the Repository will be identified by its NameSpace property, where dots are replaced by underscores.
  ---- So this case produces repository joopringelberg_nl, identified by pub:https://joopringelberg.nl/cw_servers_and_repositories/#joopringelberg_nl
  ------------------------------------------------------------------------------
  action InitialiseJoopringelbergNlRepository
    for cm:CouchdbServer$Admin
    in cm:CouchdbServer
    letA
      repo <- create role Repositories
    in
      NameSpace = "joopringelberg.nl" for repo
      AdminEndorses = true for repo

  case CreateJoopringelbergNlRepository
    aspect mm:Test

    context Server filledBy cm:CouchdbServer

    external
      state Success = 
          letE 
            couchdbserver <- context >> Server >> binding >> context
            repo <- filter couchdbserver >> Repositories >> binding with NameSpace == "joopringelberg.nl"
          in
            (exists couchdbserver >> Admin) and (exists repo) and (exists repo >> context >> Admin)
        on entry
          do for Tester
            TestSucceeded = true

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      aspect mm:Test$Tester
      perspective on extern

      perspective on Server
        only (CreateAndFill)

      action RunTest
        letA
          server <- cm:MyCouchdbApp >> CouchdbServers >> binding >> context >>= first
        in
          bind server >> extern to Server
          TestName = "CreateJoopringelbergNlRepository - create the repository joopringelberg.nl." for extern
          runContextAction mm:InitialiseJoopringelbergNlRepository for cm:CouchdbServer$Admin in server

  ------------------------------------------------------------------------------
  ---- CREATE BIGBANGSDATABASE
  ---- Creates a Database with the stable name "cw_bigbangsdatabase".
  ---- "https://perspectives.domains/cw_bigbangsdatabase"
  ---- We use this to store the public pages Introduction and Instructions in, and
  ---- the BrokerService public page and the RepositoryRegistry public page.

  ------------------------------------------------------------------------------
  action InitialiseBigBangsDatabase(source: context mm:CreateBigBangsDatabase)
    for cm:CouchdbServer$Admin
    in cm:CouchdbServer
    letA
      database <- create context cm:BespokeDatabase bound to BespokeDatabases
    in
      EnteredDatabaseName = "cw_bigbangsdatabase/" for database

      once settled
        runContextAction mm:InitialiseBigBangsDatabaseOwner(source) for cm:BespokeDatabase$CBAdmin in database >> binding >> context

  action InitialiseBigBangsDatabaseOwner(source: context mm:CreateBigBangsDatabase)
    for cm:BespokeDatabase$CBAdmin
    in cm:BespokeDatabase
    letA
      owner <- create role Owner
    in
      bind_ currentactor to owner

      once settled
        runContextAction mm:RememberBigBangsDatabaseOwner(owner) for mm:CreateBigBangsDatabase$Tester in source
        Endorsed = true for extern

      once settled
        runContextAction mm:PublishBigBangsDatabase for cm:BespokeDatabase$Owner in currentcontext

  action PublishBigBangsDatabase
    for cm:BespokeDatabase$Owner
    in cm:BespokeDatabase
    Public = true for extern

  action RememberBigBangsDatabaseOwner(owner: role cm:BespokeDatabase$Owner)
    for mm:CreateBigBangsDatabase$Tester
    in mm:CreateBigBangsDatabase
    bind owner to BespokeDatabaseOwner in ToolsApp >> binding >> context

  case CreateBigBangsDatabase
    aspect mm:Test

    context Server filledBy cm:CouchdbServer
    context ToolsApp filledBy mm:TestApp

    external
      property Finished (Boolean)
      state Success = Finished and (exists context >> ToolsApp >> binding >> context >> BespokeDatabaseOwner >> BespokeDatabaseUrl) and
        callExternal cdb:DatabaseExists( "https://perspectives.domains/", "cw_bigbangsdatabase" ) returns Boolean
        on entry
          do for Tester once settled
            TestSucceeded = true

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      aspect mm:Test$Tester

      perspective on extern
        props (Finished) verbs (SetPropertyValue, Consult)

      perspective on Server
        only (CreateAndFill)

      perspective on ToolsApp
        only (CreateAndFill)

      perspective on ToolsApp >> binding >> context >> BespokeDatabaseOwner
        only (CreateAndFill)
        props (BespokeDatabaseUrl) verbs (Consult)

      action RunTest
        letA
          -- Only when test ManageCouchdb has run, the PDR has a CouchdbServer available.
          couchdbserver <- cm:MyCouchdbApp >> CouchdbServers >> binding >> context >>= first
          toolsapp <- mm:RepositoryToolsApp
        in
          bind couchdbserver >> extern to Server
          bind toolsapp >> extern to ToolsApp
          TestName = "Create bigbangsdatabase." for extern
          runContextAction mm:InitialiseBigBangsDatabase(currentcontext) for cm:CouchdbServer$Admin in couchdbserver
          Finished = true for extern

------------------------------------------------------------------------------
  ---- ADD MODEL
  ---- This case can be used as an aspect to create individual tests for concrete models.
  ------------------------------------------------------------------------------
  action StartModelTest(namespace: String, localname: String, version: String, modelversions: String, testname: String)
    for mm:AddModel$Tester
    in mm:AddModel
    NameSpace = namespace for extern
    ModelName = localname for extern
    VersionNumber = version for extern
    ModelVersions = modelversions for extern
    TestName = testname for extern
    bind cm:MyCouchdbApp >> (filter CouchdbServers >> binding >> context >> Repositories with (Repositories$NameSpace == namespace)) >> binding >>= first to Repository
    StartTest = true for extern

  action CreateModelManifest(namespace: String, localname: String)
    for cm:Repository$Admin
    in cm:Repository
    letA
      manifest <- create role Manifests
    in
      LocalModelName = localname for manifest
      EnteredModelCuid = callExternal p:GetLocalModelCuid( "model://" + namespace + "#" + localname ) returns String for manifest

  action CreateModelVersion(version: String, modelversions: String)
    for cm:ModelManifest$Author
    in cm:ModelManifest
    letA
      modelversion <- create role Versions
    in
      Versions$Version = version for modelversion

      once settled
        runContextAction mm:UploadModelSource(modelversions) for cm:VersionedModelManifest$Author in modelversion >> binding >> context

  action UploadModelSource(modelversions: String)
    for cm:VersionedModelManifest$Author
    in cm:VersionedModelManifest
    create file "whatever" as "text/arc" in ArcFile for extern
      callExternal util:ApplyModelVersions( modelversions, callExternal p:GetLocalArcSource( extern >> ModelURIReadable ) returns String ) returns String
    Store = "Repository" for extern

    once settled
      AutoUpload = true for extern

  action AugmentModelTranslation
    for cm:VersionedModelManifest$Author
    in cm:VersionedModelManifest
    callEffect cdb:UploadOldTranslation( extern >> VersionedModelURI )
    GenerateYaml = true for Translation

  case AddModel
    aspect mm:Test

    state TesterExists = exists Tester >> binding
    
      state ExistsRepository = exists Repository >> binding

        state ManifestIsConstructed = exists (filter Repository >> binding >> context >> Manifests with (LocalModelName == origin >> extern >> ModelName)) >> binding
          on entry
            do for Tester
              bind (filter Repository >> binding >> context >> Manifests with (LocalModelName == origin >> extern >> ModelName)) >> binding >>= first to Manifest
        
        -- -- Just a single Version is expected to exist for each Manifest.
        state VersionIsConstructed = exists (Manifest >> binding >> context >> Versions >> binding)
          on entry
            do for Tester
              bind (Manifest >> binding >> context >> Versions >> binding) >>= first to Version

    external
      property NameSpace (String)
      property ModelName (String)
      property VersionNumber (String)

      -- Values like: "RepositoryTools=1.1; CouchdbManagement=12.5; Couchdb=4.0"
      property ModelVersions (String)

      property StartTest (Boolean)
      property StartParsing (Boolean)
      property YamlGenerated (Boolean)

      state CreateManifest = StartTest
        on entry
          do for Tester once settled
            runContextAction mm:CreateModelManifest(NameSpace, ModelName) for cm:Repository$Admin in context >> Repository >> binding >> context

      -- Is the Manifest role filled with the external role of the new ModelManifest?
      state CreateVersion = exists context >> Manifest >> binding
        on entry
          do for Tester once settled
            runContextAction mm:CreateModelVersion(VersionNumber, ModelVersions orElse "") for cm:ModelManifest$Author in context >> Manifest >> binding >> context
      
      state AugmentYaml = exists context >> Version >> binding >> context >> Translation >> TranslationYaml
        on entry
          do for Tester once settled
            runContextAction mm:AugmentModelTranslation for cm:VersionedModelManifest$Author in context >> Version >> binding >> context

            once settled
              TestSucceeded = true

    user Tester filledBy (sys:TheWorld$PerspectivesUsers)
      aspect mm:Test$Tester
      perspective on extern
        props (NameSpace, VersionNumber, ModelName, StartTest, StartParsing, YamlGenerated, ModelVersions) verbs (SetPropertyValue, Consult)

      perspective on Repository
        only (CreateAndFill)
      
      perspective on Manifest
        only (CreateAndFill)
      
      perspective on Version
        only (CreateAndFill)

      action RunTestTemplate
        -- Set these in the specialised versions.
        NameSpace = "perspectives.domains" for extern
        ModelName = "Files" for extern
        VersionNumber = "3.0" for extern
        TestName = "AddModel_Files - manifest, version and compiled model and translation for Files." for extern

        bind cm:MyCouchdbApp >> (filter CouchdbServers >> binding >> context >> Repositories with (Repositories$NameSpace == origin >> extern >> NameSpace)) >> binding >>= first to Repository
        StartTest = true for extern

    -- Is filled with the external role of the Repository.
    context Repository filledBy cm:Repository
    -- Is filled with the external role of the Manifest.
    context Manifest filledBy cm:ModelManifest
    -- Is filled with the external role of the VersionedModelManifest.
    context Version filledBy cm:VersionedModelManifest
