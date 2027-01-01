
// SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later


let internalChannel, internalChannelResolver, internalChannelRejecter;

// Registered by the PDR during startup; delivers user integrity choices to the PDR AVar.
let putUserIntegrityChoiceFn = null;

// This promise will resolve to an instance of the InternalChannel.
// It is used by function / module handleClientRequest that runs in the same execution context as the core.
const internalChannelPromise = new Promise(
  function (resolve, reject)
  {
    internalChannelResolver = resolve;
    internalChannelRejecter = reject;
  });

////////////////////////////////////////////////////////////////////////////////
//// SERVER SIDE RESOLVER TO INTERNAL CHANNEL
////////////////////////////////////////////////////////////////////////////////

// This function will be called from Perspectives Core if it want to set up an internal channel to a GUI.
// emitStep will be bound to the constructor Emit, finishStep will be the constructor Finish.
// Notice that it can only be called once with an actual effect on the value of the Promise
// (promises can only be resolved once).
export function createRequestEmitterImpl (emitStep, finishStep, emit)
{
  try
  {
    // Resolve internalChannelPromise made above.
    internalChannel = new InternalChannel(emitStep, finishStep, emit);
    internalChannelResolver (internalChannel);
  }
  catch(e)
  {
    internalChannelRejecter(e);
  }
}

export function retrieveRequestEmitterImpl (emit)
{
  internalChannel.setEmit( emit );
}


////////////////////////////////////////////////////////////////////////////////
//// INTERNAL CHANNEL
////////////////////////////////////////////////////////////////////////////////
class InternalChannel
{
  // emitStep will be bound to the constructor Emit, finishStep will be the constructor Finish.
  // emit must be bound to an Effect producing function.
  constructor (emitStep, finishStep, emit)
  {
    this.emitStep = emitStep;
    this.finishStep = finishStep;
    this.emit = emit;
    this.requestId = -1;
  }

  setEmit (emit)
  {
    this.emit = emit;
  }

  nextRequestId ()
  {
    this.requestId = this.requestId + 1;
    return this.requestId;
  }

  // Inform the server that this client shuts down.
  // No other requests may follow this message.
  close()
  {
    this.emit( this.finishStep({}) )();
    this.emit = function()
    {
      throw( "This client has shut down!");
    };
  }

  // Returns a promise for unsubscriber information of the form: {subject: req.subject, corrId: req.corrId}
  send ( req )
  {
    // Create a correlation identifier and store it in the request.
    if ( req.corrId == null )
    {
      req.corrId = this.nextRequestId();
    }
    // console.log( req );

    // this.emit has Purescript type:
    //    newtype Emitter m a r = Emitter (Step a r -> m Unit)
    // where m is Effect.
    // The Step a r is constructed by this.emitStep (which comes from Purescript as well).
    // Hence, calling this.emit returns a Unit result (that we are not interested in here)
    // in Effect. To actually compute that, we have to apply it (to zero arguments).
    this.emit( this.emitStep(req) )();
    // return a promise for the elementary data for unsubscribing.
    return new Promise( function( resolver /*.rejecter*/)
      {
        resolver( {subject: req.subject, corrId: req.corrId} );
      } );

  }

  unsubscribe(req)
  {
    this.send(
      {request: "Unsubscribe", subject: req.subject, predicate: req.predicate, corrId: req.corrId}
    );
  }

}

function corrId2ChannelId (corrId)
{
  return Math.floor(corrId / 1000000);
}

////////////////////////////////////////////////////////////////////////////////
//// HANDLE REQUESTS COMING IN THROUGH CHANNELS FROM CLIENTS
////////////////////////////////////////////////////////////////////////////////
let pdrResolver, pdrRejecter;
let pdrStartedIsResolved = false;
const pdrStarted = new Promise(function( resolver, rejecter)
  {
    pdrResolver = resolver;
    pdrRejecter = rejecter;
  }
  );

// These calls are implemented in accordance with the types of the functions in the core.
// The callbacks are declared as Effects, there, hence we treat them here that way.
// We could cheat and provide callbacks that do not return an Effect.
// NOTE that requests are received through the Channel Messaging API calls from clients. 
// `handleClientRequest` deals with them by using the InternalChannel's send function, 
// that has been connected by the PDR with the stream of requests the PerspectivesAPI handles.
// channels is an array of MessagePort objects. See: https://developer.mozilla.org/en-US/docs/Web/API/MessagePort
export function handleClientRequest( pdr, channels, request )
{
  const req = request.data;
  if (req.proxyRequest)
  {
    // The request can be handled right here in the SharedWorker itself.
    switch (req.proxyRequest)
    {
      case "enableTimingTracing":
        globalThis.pdrTraceTimings = true;
        console.info("[PDR] Startup timing tracing enabled");
        break;
      case "pdrStarted":
        // This will always return an answer: it is not dependent on whether the PDR has actually been started.
        channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "pdrStarted", pdrStarted: pdrStartedIsResolved});
        break;
      case "isUserLoggedIn":
        //{proxyRequest: "isUserLoggedIn", channelId: proxy.channelId}
        internalChannelPromise.then( function ()
          {
            // We return true because the sharedworker is active.
            pdrStarted
              .then(() => channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "isUserLoggedIn", isUserLoggedIn: true}))
              .catch(() => channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "isUserLoggedIn", isUserLoggedIn: false}));
          });
        break;
      case "resetAccount":
        pdr.resetAccount( req.username) (req.pouchdbuser) (req.options)
          // eslint-disable-next-line no-unexpected-multiline
          (function(success) // (Boolean -> Effect Unit)
            {
              return function() //  This function is the result of the call to resetAccount: the Effect.
              {
                channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "resetAccount", resetSuccesful: success });
              };
            })(); // The core resetAccount function results in an Effect, hence we apply it to return the (boolean) result.
        break;
      case "reCreateInstances":
        pdr.reCreateInstances (req.pouchdbuser) (req.options) 
          // eslint-disable-next-line no-unexpected-multiline
          (function(success) // (Boolean -> Effect Unit)
            {
              return function() //  This function is the result of the call to reCreateInstances: the Effect.
              {
                channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "reCreateInstances", reCreateSuccesful: success });
              };
            })(); // The core reCreateInstances function results in an Effect, hence we apply it to return the (boolean) result.
        break;
      case "recompileLocalModels":
        pdr.recompileLocalModels(req.pouchdbuser) 
          // eslint-disable-next-line no-unexpected-multiline
          (function(success) // (Boolean -> Effect Unit)
            {
              return function() //  This function is the result of the call to recompileLocalModels: the Effect.
              {
                channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "recompileLocalModels", recompileSuccesful: success });
              };
            })(); // The core recompileLocalModels function results in an Effect, hence we apply it to return the (boolean) result.
        break;
      case "recoverFromRecoveryPoint":
        pdr.recoverFromRecoveryPoint(req.pouchdbuser)
          // eslint-disable-next-line no-unexpected-multiline
          (function(success) // (Boolean -> Effect Unit)
            {
              return function() //  This function is the result of the call to recoverFromRecoveryPoint: the Effect.
              {
                channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "recoverFromRecoveryPoint", recoverSuccesful: success });
              };
            })(); // The core recoverFromRecoveryPoint function results in an Effect, hence we apply it to return the (boolean) result.
        break;
      case "createAccount":
        pdr.createAccount( req.perspectivesUser) (req.pouchdbuser) (req.runtimeOptions) (req.identityDocument)
          // eslint-disable-next-line no-unexpected-multiline
          (function({success, reason}) // ({success :: Boolean, reason :: Nullable String} -> Effect Unit)
            {
              return function() //  This function is the result of the call to createAccount: the Effect.
              {
                channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "createAccount", createSuccesful: {success, reason} });
              };
            })(); // The core createAccount function results in an Effect, hence we apply it to return the (boolean) result.
        break;
      case "removeAccount":
        pdr.removeAccount( req.username) (req.pouchdbuser) 
          // eslint-disable-next-line no-unexpected-multiline
          (function(success) // (Boolean -> Effect Unit)
            {
              return function() //  This function is the result of the call to removeAccount: the Effect.
              {
                channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "removeAccount", removeSuccesful: success });
              };
            })(); // The core removeAccount function results in an Effect, hence we apply it to return the (boolean) result.
        break;
      case "runPDR":
        runPDROnce( pdr, req, message => channels[corrId2ChannelId(req.channelId)].postMessage(message) );
        break;
      case "stopPDR":
        // See stopPDR in Main.purs. After this, the PDR can only be used again in a new worker or page.
        pdr.stopPDR( ({success, reason}) => () =>
          {
            channels[corrId2ChannelId(req.channelId)].postMessage({responseType: "WorkerResponse", serviceWorkerMessage: "stopPDR", stopSuccesful: {success, reason} });
            // Pages that still use this SharedWorker would otherwise keep it, and a page that opens would get it.
            if (success && typeof SharedWorkerGlobalScope !== "undefined" && globalThis instanceof SharedWorkerGlobalScope)
            {
              globalThis.close();
            }
          })();
        break;
      case "close":
        internalChannelPromise.then( ic => ic.close() );
        break;
      case "unsubscribe":
        internalChannelPromise.then( ic => ic.unsubscribe( req.request ) );
        break;
      // Log-configuration requests (fire-and-forget; no response sent back).
      case "setLogLevelForTopic":
        // setLogLevelForTopic :: String -> String -> Effect Unit
        pdr.setLogLevelForTopic(req.topic)(req.level)();
        break;
      case "disableLogTopic":
        // disableLogTopic :: String -> Effect Unit
        pdr.disableLogTopic(req.topic)();
        break;
      case "disableLogging":
        // disableLogging :: Effect Unit
        pdr.disableLogging()();
        break;
      case "resolveUserIntegrityChoice":
        // Deliver the end-user's choice to the PDR's userIntegrityChoice AVar.
        // choice === true  → restore the missing resource.
        // choice === false → permanently remove all dangling references.
        if (putUserIntegrityChoiceFn !== null) {
          putUserIntegrityChoiceFn(req.choice)();
        }
        channels[corrId2ChannelId(req.channelId)].postMessage({
          responseType: "WorkerResponse",
          serviceWorkerMessage: "resolveUserIntegrityChoice",
          success: true
        });
        break;
    }
  }
  else
  {
    // The request represents a call to the PDR.
    // The original client callback was saved in the SharedWorkerChannel (on the other side, i.e. the client side) and associated with the corrId.
    // Replace the callback with a function that passes on the response to the right channel.
    // The SharedWorkerChannel will apply the original client callback.
    req.reactStateSetter = function( result )
      {
        return function()
        {
          channels[corrId2ChannelId(result.corrId)].postMessage( result );
        };
      };
    // Now call the PDR.
    internalChannelPromise.then( ic => ic.send( req ) );
  }
}

// The clients that wait for the PDR to start.
let waitingForStart = null;

// Several windows can ask for the PDR at the same moment. They must share one: each PDR has its own caches
// and its own connection to the broker, and does not see what another one changes.
function runPDROnce( pdr, req, reply )
{
  if (pdrStartedIsResolved)
  {
    reply({responseType: "WorkerResponse", serviceWorkerMessage: "runPDR", startSuccesful: true });
    return;
  }
  if (waitingForStart)
  {
    waitingForStart.push( reply );
    return;
  }
  waitingForStart = [ reply ];
  function replyToAll( message )
  {
    const replies = waitingForStart;
    waitingForStart = null;
    replies.forEach( send => send( message ) );
  }
  try {
    // runPDR :: UserName -> PouchdbUser RuntimeOptions -> (Boolean -> Effect Unit) -> Effect Unit
    pdr.runPDR(req.username)(req.pouchdbuser)(req.options)
      // eslint-disable-next-line no-unexpected-multiline
      (function (success) // (Boolean -> Effect Unit), the callback.
      {
        return function () // This function is the Effect that is returned.
        {
          if (success) {
            pdrStartedIsResolved = true;
            pdrResolver(true);
          }
          else {
            pdrRejecter(false);
          }
          replyToAll({ responseType: "WorkerResponse", serviceWorkerMessage: "runPDR", startSuccesful: success });
          return {};
        };
      })();
  }
  catch (e) {
    // Return the error message to the clients.
    replyToAll({ serviceWorkerMessage: "runPDR", error: e });
  }
}

// This rather complicated setup makes it possible for the SharedWorker to pass on function sendPDRStatusMessage.
// It becomes available as a Promise in the PDR, where it is picked up by runPDR and stored in PerspectivesState.
let receivePDRStatusMessageChannelResolver;

// Use this promise in runPDR to get the channel for PDR status messages.
export const pdrStatusMessageChannel = new Promise(function( resolver, rejecter)
  {
    receivePDRStatusMessageChannelResolver = resolver;
  }
)
// This function will be called from the SharedWorker to set up the channel for PDR status messages.
export function receivePDRStatusMessageChannel( channel )
{
  receivePDRStatusMessageChannelResolver( channel );
}

// Called from the PDR during startup to register a function that delivers the user's
// integrity-choice (Boolean) into the userIntegrityChoice AVar inside PerspectivesState.
export function registerPutUserIntegrityChoice_( fn )
{
  putUserIntegrityChoiceFn = fn;
}