import { localFetch, trace } from "./fixture-worker-bootstrap.mjs";
import { validate } from "../../dist/fixture-browser/runtime.js";
import { startFixtureWorker } from "./fixture-worker-common.mjs";

startFixtureWorker(localFetch, validate, "mycontexts-fixture-worker-marker-v2", trace);
