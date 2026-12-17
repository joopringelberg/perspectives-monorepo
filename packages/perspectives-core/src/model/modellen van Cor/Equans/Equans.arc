-- Equans v1. Cor Baars. 07/11/2026. (MarketSegment and Customer extended with descriptive properties.)
-- Equans is a construction and maintenance company that is active in several market segments.
-- A MarketSegment (e.g. Healthcare) contains Customers (e.g. a hospital). A Customer has Opportunities.
-- When an Opportunity is approved in the Bid-NoBid process, a Project is created that represents its execution.
-- The Project coordinates the WorkOrders: each WorkOrder defines the kind of Technician, the material and the location.
-- WorkPreparers (and sometimes Technicians) file PurchaseRequests; Purchasing places the Orders with suppliers.
--
-- Dutch term                -> model name
-- Marktsegment              -> MarketSegment
-- Klant                     -> Customer
-- Commercieel medewerker    -> CommercialEmployee
-- Opportunity               -> Opportunity
-- Bid-NoBid                 -> BidDecision
-- Projectleider             -> ProjectLeader
-- Werkorder                 -> WorkOrder
-- Werkvoorbereider          -> WorkPreparer
-- Monteur                   -> Technician
-- Aanvraag Tot Bestelling   -> PurchaseRequest
-- Inkoop                    -> Purchaser
-- Bestelling                -> Orders
-- Leverancier               -> Supplier

domain model://corbaars.nl#Equans@1.0
  use sys for model://perspectives.domains#System
  use eq for model://corbaars.nl#Equans

  -------------------------------------------------------------------------------
  ---- PREAMBLE
  -------------------------------------------------------------------------------
  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer
        letA
          app <- create context EquansApp
          start <- create role StartContexts in sys:MySystem
        in
          bind_ app >> extern to start
          Name = "Equans" for start

  on exit
    do for sys:PerspectivesSystem$Installer
      letA
        indexedcontext <- filter sys:MySystem >> IndexedContexts with filledBy (eq:MyEquans >> extern)
        startcontext <- filter sys:MySystem >> StartContexts with filledBy (eq:MyEquans >> extern)
      in
        remove context indexedcontext
        remove role startcontext

  aspect user sys:PerspectivesSystem$Installer

  -------------------------------------------------------------------------------
  ---- EQUANS APP (root)
  -------------------------------------------------------------------------------
  case EquansApp
    indexed eq:MyEquans
    aspect sys:RootContext
    external

    user CommercialEmployee = me
      perspective on MarketSegments
        only (CreateAndFill, Remove)
        props (MarketSegmentName, SegmentStatus, Region) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (MarketSegment) ----------------
      perspective on MarketSegments >> binding >> context >> MarketSegment$CommercialEmployee
        only (Create, Fill, Remove)
      action CreateMarketSegment
        letA
          segment <- create context MarketSegment bound to MarketSegments
        in
          bind me to MarketSegment$CommercialEmployee in segment >> binding >> context
      ---------------- END PATTERN ----------------

    context MarketSegments (relational) filledBy MarketSegment

  -------------------------------------------------------------------------------
  ---- MARKET SEGMENT
  -------------------------------------------------------------------------------
  case MarketSegment
    external
      property MarketSegmentName (mandatory, String)
        readableName
      property Description (String)
      property Region (String)
      property SegmentStatus (String)
        enumeration = ("Active", "Exploring", "Paused")
      property AnnualRevenueTarget (Number)
      property StrategicFocus (Boolean)

    user CommercialEmployee (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (MarketSegmentName, Description, Region, SegmentStatus, AnnualRevenueTarget, StrategicFocus) verbs (Consult, SetPropertyValue)
      perspective on Customers
        only (CreateAndFill, Remove)
        props (CustomerName, CustomerType, City) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (Customer) ----------------
      perspective on Customers >> binding >> context >> Customer$CommercialEmployee
        only (Create, Fill, Remove)
      action CreateCustomer
        letA
          customer <- create context Customer bound to Customers
        in
          bind me to Customer$CommercialEmployee in customer >> binding >> context
      ---------------- END PATTERN ----------------

    context Customers (relational) filledBy Customer

  -------------------------------------------------------------------------------
  ---- CUSTOMER
  -------------------------------------------------------------------------------
  case Customer
    external
      property CustomerName (mandatory, String)
        readableName
      property CustomerNumber (String)
      property CustomerType (String)
        enumeration = ("Public", "Private", "SemiPublic")
      property ContactPerson (String)
      property EmailAddress (String)
      property Phone (String)
      property City (String)
      property CustomerSince (DateTime)
      property KeyAccount (Boolean)

    user CommercialEmployee (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (CustomerName, CustomerNumber, CustomerType, ContactPerson, EmailAddress, Phone, City, CustomerSince, KeyAccount) verbs (Consult, SetPropertyValue)
      perspective on Opportunities
        only (CreateAndFill, Remove)
        props (OpportunityName, BidDecision) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (Opportunity) ----------------
      perspective on Opportunities >> binding >> context >> Opportunity$CommercialEmployee
        only (Create, Fill, Remove)
      action CreateOpportunity
        letA
          opportunity <- create context Opportunity bound to Opportunities
        in
          BidDecision = "Undecided" for opportunity
          bind me to Opportunity$CommercialEmployee in opportunity >> binding >> context
      ---------------- END PATTERN ----------------

    context Opportunities (relational) filledBy Opportunity

  -------------------------------------------------------------------------------
  ---- OPPORTUNITY
  -------------------------------------------------------------------------------
  case Opportunity
    external
      property OpportunityName (mandatory, String)
        readableName
      property BidDecision (String)
        enumeration = ("Undecided", "Approved", "Rejected")

    -- A Project can only be created once the Opportunity is approved in the Bid-NoBid process.
    state ReadyForProject = extern >> BidDecision == "Approved" and not exists Project

    user CommercialEmployee (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (OpportunityName, BidDecision) verbs (Consult, SetPropertyValue)
      perspective on Project
        props (ProjectName) verbs (Consult)
      perspective on Project >> binding >> context >> Project$ProjectLeader
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)

      in context state ReadyForProject
        perspective on Project
          only (CreateAndFill)
          props (ProjectName) verbs (Consult, SetPropertyValue)
        perspective on Project >> binding >> context >> Project$CommercialEmployee
          only (Create, Fill, Remove)
        action CreateProject
          letA
            project <- create context Project bound to Project
          in
            bind me to Project$CommercialEmployee in project >> binding >> context
            create role Project$ProjectLeader in project >> binding >> context

    context Project filledBy Project

  -------------------------------------------------------------------------------
  ---- PROJECT
  -------------------------------------------------------------------------------
  case Project
    external
      property ProjectName (mandatory, String)
        readableName

    user CommercialEmployee (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (ProjectName) verbs (Consult, SetPropertyValue)
      perspective on ProjectLeader
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      -- The CommercialEmployee can follow the WorkOrders of the Project, but not change them.
      perspective on WorkOrders
        props (WorkOrderName, TechnicianType, Material, Location) verbs (Consult)

    user ProjectLeader (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (ProjectName) verbs (Consult, SetPropertyValue)
      perspective on WorkOrders
        only (CreateAndFill, Remove)
        props (WorkOrderName, TechnicianType, Material, Location) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (WorkOrder) ----------------
      perspective on WorkOrders >> binding >> context >> WorkOrder$ProjectLeader
        only (Create, Fill, Remove)
      perspective on WorkOrders >> binding >> context >> WorkOrder$WorkPreparer
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on WorkOrders >> binding >> context >> WorkOrder$Technician
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      action CreateWorkOrder
        letA
          workorder <- create context WorkOrder bound to WorkOrders
        in
          bind me to WorkOrder$ProjectLeader in workorder >> binding >> context
          create role WorkOrder$WorkPreparer in workorder >> binding >> context
          create role WorkOrder$Technician in workorder >> binding >> context
      ---------------- END PATTERN ----------------

    context WorkOrders (relational) filledBy WorkOrder

  -------------------------------------------------------------------------------
  ---- WORK ORDER
  -------------------------------------------------------------------------------
  case WorkOrder
    external
      property WorkOrderName (mandatory, String)
        readableName
      property TechnicianType (String)
      property Material (String)
      property Location (String)

    user ProjectLeader (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (WorkOrderName, TechnicianType, Material, Location) verbs (Consult, SetPropertyValue)
      perspective on WorkPreparer
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on Technician
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on PurchaseRequests
        props (RequestName, RequestedMaterial) verbs (Consult)

    user WorkPreparer (relational) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (WorkOrderName, TechnicianType, Material, Location) verbs (Consult, SetPropertyValue)
      perspective on PurchaseRequests
        only (CreateAndFill)
        props (RequestName, RequestedMaterial) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (PurchaseRequest) ----------------
      perspective on PurchaseRequests >> binding >> context >> PurchaseRequest$Requester
        only (Create, Fill, Remove)
      perspective on PurchaseRequests >> binding >> context >> PurchaseRequest$Purchaser
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      action CreatePurchaseRequest
        letA
          request <- create context PurchaseRequest bound to PurchaseRequests
        in
          bind me to PurchaseRequest$Requester in request >> binding >> context
          create role PurchaseRequest$Purchaser in request >> binding >> context
      ---------------- END PATTERN ----------------

    -- Technicians can sometimes file a PurchaseRequest as well.
    user Technician (relational) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (WorkOrderName, TechnicianType, Material, Location) verbs (Consult)
      perspective on PurchaseRequests
        only (CreateAndFill)
        props (RequestName, RequestedMaterial) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (PurchaseRequest) ----------------
      perspective on PurchaseRequests >> binding >> context >> PurchaseRequest$Requester
        only (Create, Fill, Remove)
      perspective on PurchaseRequests >> binding >> context >> PurchaseRequest$Purchaser
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      action CreatePurchaseRequest
        letA
          request <- create context PurchaseRequest bound to PurchaseRequests
        in
          bind me to PurchaseRequest$Requester in request >> binding >> context
          create role PurchaseRequest$Purchaser in request >> binding >> context
      ---------------- END PATTERN ----------------

    context PurchaseRequests (relational) filledBy PurchaseRequest

  -------------------------------------------------------------------------------
  ---- PURCHASE REQUEST
  -------------------------------------------------------------------------------
  case PurchaseRequest
    external
      property RequestName (mandatory, String)
        readableName
      property RequestedMaterial (String)

    user Requester (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (RequestName, RequestedMaterial) verbs (Consult, SetPropertyValue)
      perspective on Purchaser
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on Orders
        props (OrderName, Supplier) verbs (Consult)

    -- Purchasing processes the request by placing an order with a supplier.
    user Purchaser (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (RequestName, RequestedMaterial) verbs (Consult)
      perspective on Orders
        only (Create, Remove)
        props (OrderName, Supplier) verbs (Consult, SetPropertyValue)

    thing Orders (relational)
      property OrderName (mandatory, String)
        readableName
      property Supplier (String)
