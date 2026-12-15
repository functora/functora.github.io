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

  baseConfig = {
    "$schema" = "https://opencode.ai/config.json";
    permission = "allow";
    model = "opencode/deepseek-v4-flash-free";
    plugins = ["./functora-opencode"];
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
in
  baseConfig
  // (
    if strata == null
    then {}
    else let
      outputLimit = max strataTestedOutputLimit (strata.contextLimit / 8);
      inputLimit = max 1024 (strata.contextLimit - outputLimit);
    in {
      providers =
        baseConfig.providers
        // {
          strata = {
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
        };
    }
  )
