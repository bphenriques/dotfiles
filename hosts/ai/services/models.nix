# Files under llama-swap's models directory, by model id, pinned by revision and sha256.
let
  hf = repo: rev: files: map (path: {
    inherit path;
    sha256 = files.${path};
    url = "https://huggingface.co/${repo}/resolve/${rev}/${path}";
  }) (builtins.attrNames files);

  # Gated behind a click-through on Hugging Face, so placed by hand (see README "Models").
  manual = files: map (path: { inherit path; sha256 = files.${path}; url = null; }) (builtins.attrNames files);
in
{
  # Gufo has kernels for this exact file set only, not other quants of the same model.
  "qwen3.8-flash-next" = hf "unsloth/Qwen3.8-Flash-Next-GGUF" "d96201194f103c906994f283f504209dc8d2a10c" {
    "UD-Q4_K_XL/Qwen3.8-Flash-Next-UD-Q4_K_XL-00001-of-00004.gguf" = "acc44040f74d0e55fb89c3967056cce5dbda1bcc52e909c3ba6fc72b5e9c0858";
    "UD-Q4_K_XL/Qwen3.8-Flash-Next-UD-Q4_K_XL-00002-of-00004.gguf" = "45792ae869072d8229384c51c7c73dd959e191505252b41dd71852d9746f5ce4";
    "UD-Q4_K_XL/Qwen3.8-Flash-Next-UD-Q4_K_XL-00003-of-00004.gguf" = "8c76e79d444b16a663d9c8db54e585ed3b1da13eebd2619c37b0c355da803c82";
    "UD-Q4_K_XL/Qwen3.8-Flash-Next-UD-Q4_K_XL-00004-of-00004.gguf" = "5de8b5dbf89409acc39468decafd4a4a95b13c29d88a14b0356107897829ec36";
    "MTP/mtp-Qwen3.8-Flash-Next-shared-Q8_0.gguf" = "5ff54097406a905cf3a724c709124ceb0e3e10235ee862298969e91c96fa96e6";
    "mmproj-BF16.gguf" = "2e788f8c511d8093c7b43cb87b2fd7e14228340318057f8fb20c86df2efe2355";
  };

  "qwen3.8-27b-uncensored" =
    manual {
      "Qwen3.8-27B-Uncensored-Q4_K_M.gguf" = "3445102e9cde5d562508642c100a2f5ac3368a5a3f748442811d7a95daee3bec";
      "mmproj-Qwen3.8-27B-Uncensored-f16.gguf" = "add205b7bfdb3f71f6da36b0a82aa20928dd829a920878c602628cdfbebc5288";
    }
    ++ hf "z-lab/Qwen3.8-27B-DFlash2-GGUF" "2d9571f8ce46e151f61c6499c99dee6079e1d610" {
      "Qwen3.8-27B-DFlash2-Q4_K_M.gguf" = "1a25c56858e1ebe93f2718ac1d49d1151f9323325c1bbfd6209370f4db131ebd";
    };

  # Base plus chatrlabs' Omni and 8-step adapters, both on by default in llama-swap.nix.
  "qwen-image-2.1-omni" =
    hf "Qwen/Qwen-Image-2.1" "b3179ad355be050328e483a9dfdd9e60cd62adfa" {
      "model_index.json" = "cf1ecd104ea090855d60d8cec0895c1e9d6ee41b2f87e231b678beecd1cf7809";
      "processor/added_tokens.json" = "c0284b582e14987fbd3d5a2cb2bd139084371ed9acbae488829a1c900833c680";
      "processor/chat_template.jinja" = "3636d0f0bd6bef02654cdffdc447b79cb2cef8ab02cc75267345946291a489e4";
      "processor/merges.txt" = "8831e4f1a044471340f7c0a83d7bd71306a5b867e95fd870f74d0c5308a904d5";
      "processor/preprocessor_config.json" = "93585062a80db5e8ca038efc7726a3e6411d9db948472d81d63c6303993be8c5";
      "processor/special_tokens_map.json" = "76862e765266b85aa9459767e33cbaf13970f327a0e88d1c65846c2ddd3a1ecd";
      "processor/tokenizer.json" = "aeb13307a71acd8fe81861d94ad54ab689df773318809eed3cbe794b4492dae4";
      "processor/tokenizer_config.json" = "81ec7bb9530159b326c0bef1d0b6c33d392090524014ea3f0123a3c1eb9c2af5";
      "processor/video_preprocessor_config.json" = "59c5c9eb52182eb14c06ffb10ca9effd29adce5f238a95de23ca14a38dbd2cb1";
      "processor/vocab.json" = "ca10d7e9fb3ed18575dd1e277a2579c16d108e32f27439684afa0e10b1440910";
      "scheduler/scheduler_config.json" = "5895f3a167c14a967fe9ac70c64924ae5acc79799e0679fd12907e594a713cd1";
      "text_encoder/config.json" = "6001331949f7f86ab6d791a80b12246d4f8da5159fa08c3e62368a39f36d63a9";
      "text_encoder/generation_config.json" = "4d9818c3d27895c0058828a5f68bc7a4de80c3ae1bcdac90936ce24178063f59";
      "text_encoder/model-00001-of-00004.safetensors" = "dde00291b5f7fb92013895310a3da0ddba78674df9f10d505d375243dc01fc6f";
      "text_encoder/model-00002-of-00004.safetensors" = "9047faccc0a6d98496a52d55f27be1c94a9c259d1e283fbea0128d054a948d42";
      "text_encoder/model-00003-of-00004.safetensors" = "8c54187654c0176b73ae73785bf791dc9a14c9df7fb4310083a09d42048cb57e";
      "text_encoder/model-00004-of-00004.safetensors" = "5311532aaaeae3259eb6a7b2c600636be1159adf7ded35f53579f7d0e7d43cdd";
      "text_encoder/model.safetensors.index.json" = "859146bff8db1d617fca8b457a5223edff963bb70076b3645f2189fe0540a147";
      "transformer/config.json" = "56ae3281c4e6c2d1aa3658252d187488071815fd79bef15808bb0205fc1a2241";
      "transformer/diffusion_pytorch_model-00001-of-00002.safetensors" = "9e6bc2d641e67bf277895ea8777141044a38f3edb7101bc469b2961dd7c36b4b";
      "transformer/diffusion_pytorch_model-00002-of-00002.safetensors" = "3aaf234dcbe128530479735854a346b5e3e66283b7c11db56f836bbd1c13ebaa";
      "transformer/diffusion_pytorch_model.safetensors.index.json" = "17987f6623b1c814d0ef55a137d99142b7b3b040eb1bf241b5575dd35af803a2";
      "vae/config.json" = "9785d527b278cb8b210e9f48a8028d92a4190968ce7e24c8fc85d9d1b82f6ba2";
      "vae/diffusion_pytorch_model.safetensors" = "a07a1b7c4ee2966a1b3bdc37de9b4f983d56937e46619f709a80b6e490675417";
    }
    ++ hf "chatrlabs/Qwen-Image-2.1-Uncensored-Omni-LoRA-v0.1" "63a5339deed64c829baef5600c8c199c64d18a58" {
      "chatrlabs-omni-lora-v0.1-bf16.safetensors" = "5991a9845bc5251240febf944f653505a00966515b77073f2c639c4dfcba672a";
      "chatrlabs-omni-turbo-8step-fp32.safetensors" = "77e8863bed85e7baebd31e242810a708e11071674e42b7c21b0ff9c88cd94b43";
    };

  "embeddinggemma-2" = hf "google/embeddinggemma-2" "914f7f89142e33e77833254d9c9b90c3cef7303b" {
    "1_Pooling/config.json" = "8759bdf7c77efc7df7723f64856a593c8943b71ee38baf2a88771fbaf78438f9";
    "2_Normalize/config.json" = "cdb09dfca347a56aa2d691744e38d5ad3c7cbc2834e7181272b9a15328b82524";
    "chat_template.jinja" = "4b852efc0b9960283e735363331e6f325b33bc74bdbaa076f595bc4e9b94d85e";
    "config.json" = "b8f1e9931b57fbc054acdb445c41765d55b0074c58d145fa82839941ad1b5bb3";
    "config_sentence_transformers.json" = "031e56a498d33c349ab489a21885bcfe25b4fcba841149dc99e1e90d4a7c28f5";
    "model.safetensors" = "197a32965d4b1105faf060417baa899e193fb73cd401f42ec9295234d5553d79";
    "modules.json" = "3d02572a0455b832de67fb8e63a54981bc7e8b46e337c95e917bd8122a533bfd";
    "preprocessor_config.json" = "ea2ae257e901064abdd98dceb19f2b0da06af600bed15e0f99f5c85c37ee9d78";
    "processor_config.json" = "168f6a08522f3ce5dea596d94d003af2fd691742d4f41fe1f9d8cce76bfbf69c";
    "sentence_bert_config.json" = "b1bcd9f2dce3ae863b359e87d0710b5dbc3314a59ecb4e2f97c7778fc8e4b228";
    "tokenizer_config.json" = "17bd5d6e9364ca49a534e1502076593317c298d4a663623091ed45388f004874";
    "tokenizer.json" = "4d777ef5bdc1aa36227abdfb77c3e49e7b9c892d16e1b6bda41c393504828be4";
    "tokenizer.model" = "e594c8a90eb08d8bda498ff4747977dc827ae0c3c56b5c0d41a605a22d02ef03";
  };

  "qwen3-reranker-0.6b" = hf "Qwen/Qwen3-Reranker-0.6B" "e61197ed45024b0ed8a2d74b80b4d909f1255473" {
    "chat_template.jinja" = "6f682162495ec5b39fd9005c01b6aa2a74669379fe967039f1e2cbbe8752369d";
    "config.json" = "d479c427a9ca5295218063d4f9aca4f297ab4ac27487cca7af42c84643d51ef0";
    "generation_config.json" = "81051cd3f6e77013827148d0b8a6ead93f8ac390d5ab805f849199f0af6a08db";
    "merges.txt" = "8831e4f1a044471340f7c0a83d7bd71306a5b867e95fd870f74d0c5308a904d5";
    "model.safetensors" = "27cd75a405b9c1b46b59abfd88aaa209e6fed2a1972cde9b70e7659537c5e65b";
    "tokenizer.json" = "aeb13307a71acd8fe81861d94ad54ab689df773318809eed3cbe794b4492dae4";
    "tokenizer_config.json" = "253153d0738ceb4c668d2eff957714dd2bea0b56de772a9fdccd96cbf517e6a0";
    "vocab.json" = "ca10d7e9fb3ed18575dd1e277a2579c16d108e32f27439684afa0e10b1440910";
  };
}
