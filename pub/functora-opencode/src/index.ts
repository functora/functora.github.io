import { Plugin } from "@opencode/plugin";
import { setupFunctoraOpencode } from "./setup.js";

export default Plugin.define({
  id: "functora-opencode",
  setup: setupFunctoraOpencode,
});
