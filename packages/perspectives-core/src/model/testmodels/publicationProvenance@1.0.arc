domain model://joopringelberg.nl#PublicationProvenance@1.0
  use sys for model://perspectives.domains#System
  use this for model://joopringelberg.nl#PublicationProvenance
  use mm for model://joopringelberg.nl#RepositoryTools@1.0
  use cm for model://perspectives.domains#CouchdbManagement

  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer
        letA
          app <- create context TestApp
          start <- create role StartContexts in sys:MySystem
        in
          bind_ app >> extern to start
          Name = "Publication provenance tests" for start
          IsSystemModel = false for start

  aspect user sys:PerspectivesSystem$Installer

  case TestApp
    indexed this:PublicationProvenanceApp
    aspect sys:RootContext

    user Manager = sys:Me
      perspective on Tests
        only (CreateAndFill, RemoveContext)
      perspective on Tests >> binding >> context >> Tester
        only (Create, Fill)

    context Tests (relational) filledBy mm:Test

  -- Publishes this test model, never an existing production model.
  case PublishProbe
    aspect mm:AddModel

    user Tester
      aspect mm:Test$Tester
      aspect mm:AddModel$Tester

      action RunTest
        TestName = "Publish PublicationProvenance and verify property authority" for extern
        NameSpace = "joopringelberg.nl" for extern
        ModelName = "PublicationProvenance" for extern
        VersionNumber = "1.0" for extern
        bind cm:MyCouchdbApp >> (filter CouchdbServers >> binding >> context >> Repositories with (Repositories$NameSpace == origin >> extern >> NameSpace)) >> binding >>= first to Repository
        StartTest = true for extern

    aspect context mm:AddModel$Repository
    aspect context mm:AddModel$Manifest
    aspect context mm:AddModel$Version
