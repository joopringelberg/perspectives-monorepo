-- Copyright Joop Ringelberg 2026.

domain model://perspectives.domains#ModelTestGroups@1.0
  use sys for model://perspectives.domains#System
  use mtg for model://perspectives.domains#ModelTestGroups
  use cm for model://perspectives.domains#CouchdbManagement

  -------------------------------------------------------------------------------
  ---- SETTING UP
  -------------------------------------------------------------------------------
  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer
        letA
          -- This is to add an entry to the Start Contexts in System.
          app <- create context ModelTestGroupApp
          start <- create role StartContexts in sys:MySystem
        in
          -- Being a RootContext, too, Installer can fill a new instance
          -- of StartContexts with it.
          bind_ app >> extern to start
          Name = "Model Test Group App" for start
          IsSystemModel = true for start

  on exit
    do for sys:PerspectivesSystem$Installer
      letA
        indexedcontext <- filter sys:MySystem >> IndexedContexts with filledBy (mtg:MyTestGroupApp >> extern)
        startcontext <- filter sys:MySystem >> StartContexts with filledBy (mtg:MyTestGroupApp >> extern)
      in
        remove role startcontext

  aspect user sys:PerspectivesSystem$Installer

  action RegisterIncomingModelTestGroup(source: context mtg:ModelTestGroup)
    for mtg:ModelTestGroupApp$Manager
    in mtg:ModelTestGroupApp
    letA
      registered <- filter (ModelTestGroups union IncomingModelTestGroups) with filledBy (source >> extern)
      unregistered <- filter source >> extern with not exists registered
    in
      bind unregistered to IncomingModelTestGroups
  
  -------------------------------------------------------------------------------
  ---- INDEXED CONTEXT
  -------------------------------------------------------------------------------
  case ModelTestGroupApp
    indexed mtg:MyTestGroupApp
    aspect sys:RootContext
    external
    
    user Manager = me
      perspective on ModelTestGroups
        only (CreateAndFill, RemoveContext)
        props (Name) verbs (Consult)
      perspective on ModelTestGroups >> binding >> context >> Developer
        only (Create, Fill)
      perspective on IncomingModelTestGroups 
        only (Create, Fill)
        props (Name) verbs (Consult)

      action CreateModelTestGroup
        letA
          group <- create context ModelTestGroup bound to ModelTestGroups
        in
          bind me to Developer in group >> binding >> context

    context ModelTestGroups (relational) filledBy ModelTestGroup

    context IncomingModelTestGroups (relational) filledBy ModelTestGroup

  case ModelTestGroup
    external
      aspect sys:RoleWithName
    
    user Developer filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (Name) verbs (Consult, SetPropertyValue)

      perspective on Participants
        only (Create, Fill, Remove)
        props (FirstName,LastName) verbs (Consult)
        props (UpdateModel) verbs (Consult, SetPropertyValue)
      
      perspective on Model
        only (Create, Fill, Remove)
      
      action UpdateParticipantsModel
        UpdateModel = true for Participants
      
      action ResetParticipantState 
        UpdateModel = false for Participants

      action CreateModel
        create role Model
      
      screen
        who
          Participants
            master
              fillfrom sys:TheWorld >> PerspectivesUsers >> binder sys:SocialEnvironment$Persons
              with props (LastName)
            detail
              with props (FirstName, LastName)
        what
          row
            markdown <### Manage your model test group
                      * Add participants on the left.
                      * [[action: CreateModel|Create a model role first]]
                      * Then copy a **public instance** of a Versions instance in a ModelManifest and fill the new Model role with it. 

                      Update the model in your participants installation with the context action [[action: UpdateParticipantsModel| Update model]].
                     >
          row
            form External
        where
          Model
            master
              only (Fill, Remove)
            detail

    user Participants (relational) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      property UpdateModel (Boolean)
      state RegisterIncoming = letE
          group <- context >> extern
        in
          (exists binding) and (not exists (filter mtg:MyTestGroupApp >> (ModelTestGroups union IncomingModelTestGroups) with filledBy group))
        on entry
          do for Participants
            runContextAction mtg:RegisterIncomingModelTestGroup(currentcontext) for mtg:ModelTestGroupApp$Manager in mtg:MyTestGroupApp
      state RunUpdate = UpdateModel
        on entry
          do for Participants
            runRoleAction UpdateModel for Visitor on (context >> Model >> binding) in (context >> Model >> binding >> context)
            once settled
              UpdateModel = false
      
      perspective on External
        props (Name)

      perspective on Model
        props (ModelURIReadable, LastChangeDT) verbs (Consult)

      perspective on Participants
        selfonly
        props (UpdateModel) verbs (Consult, SetPropertyValue)
      
      perspective on Developer
        props (FirstName, LastName) verbs (Consult)

      screen
        who
          Developer
            master
              with props (FirstName, LastName)
            detail
        what
          row
            markdown <### The developer can update your installation
                      By participating in this model group, you grant the developer the right
                      to update the model in your installation at his discretion.
                     >
          row
            form External
        where
          Model
            master
            detail

    thing Model filledBy public cm:ModelManifest$Versions