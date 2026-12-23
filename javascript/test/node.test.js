import * as bart from "../lib/node.js";
import { plotSuite } from "./plots.js";
import { suite } from "./suite.js";
import { wrapperSuite } from "./wrappers.js";
import { multiclassSuite } from "./multiclass.js";
import { diagnosticsSuite } from "./diagnostics.js";
import { studiesSuite } from "./studies.js";
import { extendedSuite } from "./extended.js";
import { checksSuite } from "./checks.js";

suite("node", bart, { threaded: true });
plotSuite("node", bart, { files: true });
wrapperSuite("node", bart, { threaded: true });
multiclassSuite("node", bart, { threaded: true });
diagnosticsSuite("node", bart, { threaded: true });
studiesSuite("node", bart, { threaded: true });
extendedSuite("node", bart, { threaded: true });
checksSuite("node", bart);
