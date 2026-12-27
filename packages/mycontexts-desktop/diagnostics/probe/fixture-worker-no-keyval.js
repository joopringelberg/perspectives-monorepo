import { localFetch, trace } from "./fixture-worker-bootstrap.mjs";
import { validate } from "../../dist/fixture-browser/runtime-no-keyval.js";
import { startFixtureWorker } from "./fixture-worker-common.mjs";

startFixtureWorker(localFetch, validate, "mycontexts-fixture-worker-no-keyval-marker-v2", trace);
