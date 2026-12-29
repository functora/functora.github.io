{
  llamaCppBaseURL,
  strata ? null,
}: let
  openAiCompatiblePackage = "@opencode/ai/providers/openai-compatible";
  max = left: right:
    if left > right
    then left
    else right;

  mkModels = models:
    builtins.listToAttrs (map (model: {
        name = model;
        value.name = model;
      })
      models);

  mkProviderEntry = name: provider:
    if provider == null
    then {}
    else {${name} = provider;};

  baseConfig = {
    "$schema" = "https://opencode.ai/config.json";
    permission = "allow";
    model = "opencode/deepseek-v4-flash-free";
    plugins = ["./plugins/functora-opencode" "./plugins/opencode-goal"];
    providers = {
      "llama-cpp" = {
        package = openAiCompatiblePackage;
        name = "llama-cpp";
        settings.baseURL = llamaCppBaseURL;
        models = mkModels ["self-hosted"];
      };
    };
  };

  strataTestedOutputLimit = 4096;
  strataLowReasoningBudget = 2048;
  strataExtendedReasoningBudget = 4096;

  strataProvider =
    if strata == null
    then null
    else let
      outputLimit = max strataTestedOutputLimit (strata.contextLimit / 8);
      inputLimit = max 1024 (strata.contextLimit - outputLimit);
    in {
      package = openAiCompatiblePackage;
      name = "Strata (local)";
      settings = {
        baseURL = strata.baseURL;
        apiKey = "strata-local";
      };
      models = {
        ${strata.model} = {
          name = "Inkling-2-Mini (Strata, local)";
          type = "chat";
          capabilities = {
            tools = true;
            input = ["text"];
            output = ["text"];
            reasoning.supported = false;
          };
          compatibility.reasoningField = "reasoning_content";
          variants = [
            {
              id = "low";
              settings.reasoningEffort = "low";
              body.reasoning_budget_tokens = strataLowReasoningBudget;
            }
            {
              id = "none";
              body.reasoning_effort = "none";
            }
            {
              id = "budget";
              body.reasoning_budget_tokens = strataExtendedReasoningBudget;
            }
          ];
          limit = {
            context = strata.contextLimit;
            input = inputLimit;
            output = outputLimit;
          };
        };
      };
    };

  providers =
    baseConfig.providers
    // mkProviderEntry "strata" strataProvider;
in
  baseConfig // {inherit providers;}
