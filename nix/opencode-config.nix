{
  llamaCppBaseURL,
  strata ? null,
  omniroute ? null,
  router9 ? null,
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

  mkLocalGatewayProvider = name: gateway: {
    package = openAiCompatiblePackage;
    inherit name;
    # Leave apiKey unset. OpenCode treats a configured provider without
    # credentials as keyless and passes `false` to the provider package,
    # so no ambient key is read and no Authorization header is sent.
    settings = {
      baseURL = gateway.baseURL;
    };
    # OpenCode discovers the gateway catalog from /v1/models in the background.
    discovery = {
      format = "openai";
    };
  };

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
      "free-api" = {
        package = openAiCompatiblePackage;
        name = "free-api";
        settings = {
          baseURL = "https://openai.good.hidns.vip/v1";
          apiKey = "https://github.com/smanx/free-api";
        };
        models = mkModels [
          "deepseek-ai/deepseek-v4-flash-0731"
          "minimaxai/minimax-m3"
          "z-ai/glm-5.2"
          "moonshotai/kimi-k3"
          "qwen3.8-flash"
          "nvidia/nemotron-3-ultra-550b-a55b"
          "ai-model"
          "qwen3.8-max"
          "deepseek-v4-flash-thinking"
          "grok-4.20-fast"
        ];
      };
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

  omnirouteProvider =
    if omniroute == null
    then null
    else mkLocalGatewayProvider "OmniRoute (local)" omniroute;

  router9Provider =
    if router9 == null
    then null
    else mkLocalGatewayProvider "router9 (local)" router9;

  providers =
    baseConfig.providers
    // mkProviderEntry "strata" strataProvider
    // mkProviderEntry "omniroute" omnirouteProvider
    // mkProviderEntry "router9" router9Provider;
in
  baseConfig // {inherit providers;}
