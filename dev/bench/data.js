window.BENCHMARK_DATA = {
  "lastUpdate": 1798436591668,
  "repoUrl": "https://github.com/wwbrannon/arl",
  "entries": {
    "Benchmark": [
      {
        "commit": {
          "author": {
            "username": "wwbrannon"
          },
          "committer": {
            "username": "wwbrannon"
          },
          "id": "d973525",
          "message": "first benchmark baseline",
          "timestamp": "2026-02-06T23:37:09Z",
          "url": "https://github.com/wwbrannon/arl/commit/d973525"
        },
        "date": 1738888554000,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "unit": "ms",
            "value": 0.03321003
          },
          {
            "name": "tokenizer/strings/100 chars",
            "unit": "ms",
            "value": 0.2515555
          },
          {
            "name": "tokenizer/strings/1K chars",
            "unit": "ms",
            "value": 2.375786
          },
          {
            "name": "tokenizer/strings/10K chars",
            "unit": "ms",
            "value": 24.8986
          },
          {
            "name": "tokenizer/nested/10 levels",
            "unit": "ms",
            "value": 0.122631
          },
          {
            "name": "tokenizer/nested/50 levels",
            "unit": "ms",
            "value": 0.366212
          },
          {
            "name": "tokenizer/nested/100 levels",
            "unit": "ms",
            "value": 0.675393
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "unit": "ms",
            "value": 0.549564
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "unit": "ms",
            "value": 5.561261
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "unit": "ms",
            "value": 51.73489
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "unit": "ms",
            "value": 0.04108204
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "unit": "ms",
            "value": 0.04395214
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "unit": "ms",
            "value": 1.392873
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "unit": "ms",
            "value": 22.59879
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "unit": "ms",
            "value": 26.95916
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "unit": "ms",
            "value": 34.72926
          },
          {
            "name": "parser/flat/10 elements",
            "unit": "ms",
            "value": 0.136981
          },
          {
            "name": "parser/flat/100 elements",
            "unit": "ms",
            "value": 1.057636
          },
          {
            "name": "parser/flat/1000 elements",
            "unit": "ms",
            "value": 10.72324
          },
          {
            "name": "parser/nested/Depth 5",
            "unit": "ms",
            "value": 0.1559639
          },
          {
            "name": "parser/nested/Depth 10",
            "unit": "ms",
            "value": 0.2971475
          },
          {
            "name": "parser/nested/Depth 20",
            "unit": "ms",
            "value": 0.5923269
          },
          {
            "name": "parser/sugar/Single quote expr",
            "unit": "ms",
            "value": 0.187862
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "unit": "ms",
            "value": 1.896742
          },
          {
            "name": "parser/nulls/Few NULLs",
            "unit": "ms",
            "value": 0.09844103
          },
          {
            "name": "parser/nulls/100 NULLs",
            "unit": "ms",
            "value": 1.159644
          },
          {
            "name": "parser/real/fibonacci.arl",
            "unit": "ms",
            "value": 6.966843
          },
          {
            "name": "parser/real/quicksort.arl",
            "unit": "ms",
            "value": 8.305944
          },
          {
            "name": "parser/real/macro-examples.arl",
            "unit": "ms",
            "value": 10.07099
          },
          {
            "name": "macro/simple/Simple macro",
            "unit": "ms",
            "value": 0.404465
          },
          {
            "name": "macro/complex/Complex macro",
            "unit": "ms",
            "value": 0.830824
          },
          {
            "name": "macro/nested/Nested macros",
            "unit": "ms",
            "value": 1.584671
          },
          {
            "name": "macro/hygiene/With hygiene",
            "unit": "ms",
            "value": 1.764046
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "unit": "ms",
            "value": 11.65944
          },
          {
            "name": "macro/real/macro-examples.arl",
            "unit": "ms",
            "value": 506.294
          },
          {
            "name": "eval/arithmetic/Single add",
            "unit": "ms",
            "value": 0.3671141
          },
          {
            "name": "eval/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.785683
          },
          {
            "name": "eval/arithmetic/Many adds",
            "unit": "ms",
            "value": 2.073288
          },
          {
            "name": "eval/calls/1 arg",
            "unit": "ms",
            "value": 0.2924736
          },
          {
            "name": "eval/calls/5 args",
            "unit": "ms",
            "value": 0.6286325
          },
          {
            "name": "eval/calls/10 args",
            "unit": "ms",
            "value": 1.031478
          },
          {
            "name": "eval/special/if",
            "unit": "ms",
            "value": 0.4316275
          },
          {
            "name": "eval/special/define",
            "unit": "ms",
            "value": 0.5271779
          },
          {
            "name": "eval/special/lambda",
            "unit": "ms",
            "value": 0.6201661
          },
          {
            "name": "eval/special/begin",
            "unit": "ms",
            "value": 0.4367731
          },
          {
            "name": "eval/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 4.18159
          },
          {
            "name": "eval/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 9.667451
          },
          {
            "name": "eval/recursive/factorial(100)",
            "unit": "ms",
            "value": 2.673774
          },
          {
            "name": "eval/recursive/factorial(500)",
            "unit": "ms",
            "value": 12.82296
          },
          {
            "name": "eval/closures/Create closure",
            "unit": "ms",
            "value": 0.3451791
          },
          {
            "name": "eval/closures/Call closure",
            "unit": "ms",
            "value": 0.476625
          },
          {
            "name": "eval/real/fibonacci.arl",
            "unit": "ms",
            "value": 419.5007
          },
          {
            "name": "eval/real/quicksort.arl",
            "unit": "ms",
            "value": 496.0655
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "unit": "ms",
            "value": 0.2890499
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "unit": "ms",
            "value": 0.5854389
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "unit": "ms",
            "value": 0.2807269
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "unit": "ms",
            "value": 0.2836791
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "unit": "ms",
            "value": 0.2869589
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "unit": "ms",
            "value": 0.3146339
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "unit": "ms",
            "value": 0.4593231
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "unit": "ms",
            "value": 0.491385
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "unit": "ms",
            "value": 1.408043
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "unit": "ms",
            "value": 10.22312
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "unit": "ms",
            "value": 0.4531321
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "unit": "ms",
            "value": 1.089063
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "unit": "ms",
            "value": 0.552188
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "unit": "ms",
            "value": 1.265486
          },
          {
            "name": "stdlib/compose/Single function",
            "unit": "ms",
            "value": 0.2921046
          },
          {
            "name": "stdlib/compose/Two composed",
            "unit": "ms",
            "value": 0.4239605
          },
          {
            "name": "stdlib/compose/Three composed",
            "unit": "ms",
            "value": 0.552147
          },
          {
            "name": "stdlib/strings/str (2 args)",
            "unit": "ms",
            "value": 3.796621
          },
          {
            "name": "stdlib/strings/str (5 args)",
            "unit": "ms",
            "value": 8.862724
          },
          {
            "name": "stdlib/strings/str (10 args)",
            "unit": "ms",
            "value": 19.10426
          },
          {
            "name": "stdlib/predicates/null?",
            "unit": "ms",
            "value": 0.2789026
          },
          {
            "name": "stdlib/predicates/list?",
            "unit": "ms",
            "value": 0.5615565
          },
          {
            "name": "stdlib/predicates/number?",
            "unit": "ms",
            "value": 0.2879635
          },
          {
            "name": "stdlib/predicates/string?",
            "unit": "ms",
            "value": 0.249116
          },
          {
            "name": "stdlib/construction/cons (single)",
            "unit": "ms",
            "value": 0.581093
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "unit": "ms",
            "value": 1.9311
          },
          {
            "name": "stdlib/construction/append (large)",
            "unit": "ms",
            "value": 2.850484
          },
          {
            "name": "stdlib/construction/range (10)",
            "unit": "ms",
            "value": 0.5781821
          },
          {
            "name": "stdlib/construction/range (100)",
            "unit": "ms",
            "value": 0.725946
          },
          {
            "name": "stdlib/nested/map then filter",
            "unit": "ms",
            "value": 0.727996
          },
          {
            "name": "stdlib/nested/filter then map",
            "unit": "ms",
            "value": 0.6832241
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "unit": "ms",
            "value": 1.064483
          },
          {
            "name": "interop/calls/mean positional",
            "unit": "ms",
            "value": 1.103925
          },
          {
            "name": "interop/calls/mean named",
            "unit": "ms",
            "value": 1.144412
          },
          {
            "name": "interop/calls/seq positional",
            "unit": "ms",
            "value": 0.477076
          },
          {
            "name": "interop/calls/seq named",
            "unit": "ms",
            "value": 0.5616795
          },
          {
            "name": "interop/objects/vector",
            "unit": "ms",
            "value": 0.9950289
          },
          {
            "name": "interop/objects/list",
            "unit": "ms",
            "value": 1.040375
          },
          {
            "name": "interop/objects/data.frame",
            "unit": "ms",
            "value": 1.140579
          },
          {
            "name": "interop/objects/formula",
            "unit": "ms",
            "value": 0.3717265
          },
          {
            "name": "modules/import/import binding",
            "unit": "ms",
            "value": 1314.776
          },
          {
            "name": "modules/import/import control",
            "unit": "ms",
            "value": 1310.824
          },
          {
            "name": "modules/load_run/load",
            "unit": "ms",
            "value": 1298.868
          },
          {
            "name": "modules/load_run/run",
            "unit": "ms",
            "value": 1324.567
          },
          {
            "name": "e2e/synthetic/Micro",
            "unit": "ms",
            "value": 1338.518
          },
          {
            "name": "e2e/synthetic/Small",
            "unit": "ms",
            "value": 1319.635
          },
          {
            "name": "e2e/synthetic/Medium",
            "unit": "ms",
            "value": 1389.525
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "unit": "ms",
            "value": 1338.353
          },
          {
            "name": "e2e/strings/1K string",
            "unit": "ms",
            "value": 1277.089
          },
          {
            "name": "e2e/strings/10K string",
            "unit": "ms",
            "value": 1333.116
          },
          {
            "name": "e2e/args/50 args",
            "unit": "ms",
            "value": 1280.531
          },
          {
            "name": "e2e/args/100 args",
            "unit": "ms",
            "value": 1289.522
          },
          {
            "name": "e2e/repl/REPL session",
            "unit": "ms",
            "value": 1271.755
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "unit": "ms",
            "value": 1634.033
          },
          {
            "name": "e2e/real/quicksort.arl",
            "unit": "ms",
            "value": 1714.057
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "unit": "ms",
            "value": 1726.341
          }
        ]
      },
      {
        "commit": {
          "author": {
            "username": "wwbrannon"
          },
          "committer": {
            "username": "wwbrannon"
          },
          "id": "effbe9f",
          "message": "second benchmark baseline",
          "timestamp": "2026-02-10T07:53:35Z",
          "url": "https://github.com/wwbrannon/arl/commit/effbe9f"
        },
        "date": 1739177613000,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "unit": "ms",
            "value": 0.03521913
          },
          {
            "name": "tokenizer/strings/100 chars",
            "unit": "ms",
            "value": 0.05030702
          },
          {
            "name": "tokenizer/strings/1K chars",
            "unit": "ms",
            "value": 0.157563
          },
          {
            "name": "tokenizer/strings/10K chars",
            "unit": "ms",
            "value": 1.242177
          },
          {
            "name": "tokenizer/nested/10 levels",
            "unit": "ms",
            "value": 0.1043861
          },
          {
            "name": "tokenizer/nested/50 levels",
            "unit": "ms",
            "value": 0.2296818
          },
          {
            "name": "tokenizer/nested/100 levels",
            "unit": "ms",
            "value": 0.386466
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "unit": "ms",
            "value": 0.4475971
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "unit": "ms",
            "value": 4.267977
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "unit": "ms",
            "value": 42.70047
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "unit": "ms",
            "value": 0.03534206
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "unit": "ms",
            "value": 0.03591622
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "unit": "ms",
            "value": 0.09680097
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "unit": "ms",
            "value": 14.68608
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "unit": "ms",
            "value": 18.43549
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "unit": "ms",
            "value": 18.91785
          },
          {
            "name": "parser/flat/10 elements",
            "unit": "ms",
            "value": 0.1327579
          },
          {
            "name": "parser/flat/100 elements",
            "unit": "ms",
            "value": 1.041216
          },
          {
            "name": "parser/flat/1000 elements",
            "unit": "ms",
            "value": 10.39742
          },
          {
            "name": "parser/nested/Depth 5",
            "unit": "ms",
            "value": 0.151413
          },
          {
            "name": "parser/nested/Depth 10",
            "unit": "ms",
            "value": 0.2892551
          },
          {
            "name": "parser/nested/Depth 20",
            "unit": "ms",
            "value": 0.5716016
          },
          {
            "name": "parser/sugar/Single quote expr",
            "unit": "ms",
            "value": 0.1758081
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "unit": "ms",
            "value": 1.734915
          },
          {
            "name": "parser/nulls/Few NULLs",
            "unit": "ms",
            "value": 0.09319303
          },
          {
            "name": "parser/nulls/100 NULLs",
            "unit": "ms",
            "value": 1.071248
          },
          {
            "name": "parser/real/fibonacci.arl",
            "unit": "ms",
            "value": 6.443724
          },
          {
            "name": "parser/real/quicksort.arl",
            "unit": "ms",
            "value": 7.864723
          },
          {
            "name": "parser/real/macro-examples.arl",
            "unit": "ms",
            "value": 9.225041
          },
          {
            "name": "macro/simple/Simple macro",
            "unit": "ms",
            "value": 0.4510002
          },
          {
            "name": "macro/complex/Complex macro",
            "unit": "ms",
            "value": 0.7974706
          },
          {
            "name": "macro/nested/Nested macros",
            "unit": "ms",
            "value": 1.638278
          },
          {
            "name": "macro/hygiene/With hygiene",
            "unit": "ms",
            "value": 1.17752
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "unit": "ms",
            "value": 6.454302
          },
          {
            "name": "macro/real/macro-examples.arl",
            "unit": "ms",
            "value": 163.9165
          },
          {
            "name": "eval/arithmetic/Single add",
            "unit": "ms",
            "value": 0.3590985
          },
          {
            "name": "eval/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.7460361
          },
          {
            "name": "eval/arithmetic/Many adds",
            "unit": "ms",
            "value": 1.906459
          },
          {
            "name": "eval/calls/1 arg",
            "unit": "ms",
            "value": 0.28577
          },
          {
            "name": "eval/calls/5 args",
            "unit": "ms",
            "value": 0.5974111
          },
          {
            "name": "eval/calls/10 args",
            "unit": "ms",
            "value": 0.9791621
          },
          {
            "name": "eval/special/if",
            "unit": "ms",
            "value": 0.3490535
          },
          {
            "name": "eval/special/define",
            "unit": "ms",
            "value": 0.3486231
          },
          {
            "name": "eval/special/lambda",
            "unit": "ms",
            "value": 0.5734465
          },
          {
            "name": "eval/special/begin",
            "unit": "ms",
            "value": 0.3986021
          },
          {
            "name": "eval/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 3.506566
          },
          {
            "name": "eval/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 8.760634
          },
          {
            "name": "eval/recursive/factorial(100)",
            "unit": "ms",
            "value": 2.737324
          },
          {
            "name": "eval/recursive/factorial(500)",
            "unit": "ms",
            "value": 12.92367
          },
          {
            "name": "eval/closures/Create closure",
            "unit": "ms",
            "value": 0.216234
          },
          {
            "name": "eval/closures/Call closure",
            "unit": "ms",
            "value": 0.235914
          },
          {
            "name": "eval/real/fibonacci.arl",
            "unit": "ms",
            "value": 122.5692
          },
          {
            "name": "eval/real/quicksort.arl",
            "unit": "ms",
            "value": 155.4289
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "unit": "ms",
            "value": 0.2788615
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "unit": "ms",
            "value": 0.33661
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "unit": "ms",
            "value": 0.2752126
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "unit": "ms",
            "value": 0.2752536
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "unit": "ms",
            "value": 0.2789641
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "unit": "ms",
            "value": 0.3010221
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "unit": "ms",
            "value": 0.4450346
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "unit": "ms",
            "value": 0.4564531
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "unit": "ms",
            "value": 1.324608
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "unit": "ms",
            "value": 10.60311
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "unit": "ms",
            "value": 0.4442965
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "unit": "ms",
            "value": 1.165651
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "unit": "ms",
            "value": 0.521807
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "unit": "ms",
            "value": 1.263907
          },
          {
            "name": "stdlib/compose/Single function",
            "unit": "ms",
            "value": 0.2890909
          },
          {
            "name": "stdlib/compose/Two composed",
            "unit": "ms",
            "value": 0.4088725
          },
          {
            "name": "stdlib/compose/Three composed",
            "unit": "ms",
            "value": 0.5296995
          },
          {
            "name": "stdlib/strings/str (2 args)",
            "unit": "ms",
            "value": 0.679862
          },
          {
            "name": "stdlib/strings/str (5 args)",
            "unit": "ms",
            "value": 1.320856
          },
          {
            "name": "stdlib/strings/str (10 args)",
            "unit": "ms",
            "value": 2.370887
          },
          {
            "name": "stdlib/predicates/null?",
            "unit": "ms",
            "value": 0.219678
          },
          {
            "name": "stdlib/predicates/list?",
            "unit": "ms",
            "value": 0.5328769
          },
          {
            "name": "stdlib/predicates/number?",
            "unit": "ms",
            "value": 0.2698209
          },
          {
            "name": "stdlib/predicates/string?",
            "unit": "ms",
            "value": 0.2368982
          },
          {
            "name": "stdlib/construction/cons (single)",
            "unit": "ms",
            "value": 0.5385759
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "unit": "ms",
            "value": 0.868954
          },
          {
            "name": "stdlib/construction/append (large)",
            "unit": "ms",
            "value": 1.149804
          },
          {
            "name": "stdlib/construction/range (10)",
            "unit": "ms",
            "value": 0.4245141
          },
          {
            "name": "stdlib/construction/range (100)",
            "unit": "ms",
            "value": 0.5730775
          },
          {
            "name": "stdlib/nested/map then filter",
            "unit": "ms",
            "value": 0.700444
          },
          {
            "name": "stdlib/nested/filter then map",
            "unit": "ms",
            "value": 0.664774
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "unit": "ms",
            "value": 1.012516
          },
          {
            "name": "interop/calls/mean positional",
            "unit": "ms",
            "value": 1.05165
          },
          {
            "name": "interop/calls/mean named",
            "unit": "ms",
            "value": 1.078054
          },
          {
            "name": "interop/calls/seq positional",
            "unit": "ms",
            "value": 0.464407
          },
          {
            "name": "interop/calls/seq named",
            "unit": "ms",
            "value": 0.5241851
          },
          {
            "name": "interop/objects/vector",
            "unit": "ms",
            "value": 0.936399
          },
          {
            "name": "interop/objects/list",
            "unit": "ms",
            "value": 0.9574934
          },
          {
            "name": "interop/objects/data.frame",
            "unit": "ms",
            "value": 1.038386
          },
          {
            "name": "interop/objects/formula",
            "unit": "ms",
            "value": 0.3497916
          },
          {
            "name": "modules/import/import binding",
            "unit": "ms",
            "value": 82.29299
          },
          {
            "name": "modules/import/import control",
            "unit": "ms",
            "value": 77.85701
          },
          {
            "name": "modules/load_run/load",
            "unit": "ms",
            "value": 80.61578
          },
          {
            "name": "modules/load_run/run",
            "unit": "ms",
            "value": 79.46366
          },
          {
            "name": "e2e/synthetic/Micro",
            "unit": "ms",
            "value": 83.09599
          },
          {
            "name": "e2e/synthetic/Small",
            "unit": "ms",
            "value": 83.29316
          },
          {
            "name": "e2e/synthetic/Medium",
            "unit": "ms",
            "value": 117.1897
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "unit": "ms",
            "value": 96.60463
          },
          {
            "name": "e2e/strings/1K string",
            "unit": "ms",
            "value": 76.87176
          },
          {
            "name": "e2e/strings/10K string",
            "unit": "ms",
            "value": 79.61944
          },
          {
            "name": "e2e/args/50 args",
            "unit": "ms",
            "value": 79.37612
          },
          {
            "name": "e2e/args/100 args",
            "unit": "ms",
            "value": 88.10787
          },
          {
            "name": "e2e/repl/REPL session",
            "unit": "ms",
            "value": 79.95223
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "unit": "ms",
            "value": 204.1272
          },
          {
            "name": "e2e/real/quicksort.arl",
            "unit": "ms",
            "value": 254.4768
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "unit": "ms",
            "value": 228.1942
          }
        ]
      },
      {
        "commit": {
          "author": {
            "username": "William Brannon"
          },
          "committer": {
            "username": "William Brannon"
          },
          "id": "0f81844",
          "message": "fix up benchmark vignette",
          "timestamp": "2026-02-14T05:45:57-05:00",
          "url": "https://github.com/wwbrannon/arl/commit/0f81844"
        },
        "date": 1771061898000,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "unit": "ms",
            "value": 0.0344795
          },
          {
            "name": "tokenizer/strings/100 chars",
            "unit": "ms",
            "value": 0.044667
          },
          {
            "name": "tokenizer/strings/1K chars",
            "unit": "ms",
            "value": 0.137084
          },
          {
            "name": "tokenizer/strings/10K chars",
            "unit": "ms",
            "value": 1.076604
          },
          {
            "name": "tokenizer/nested/10 levels",
            "unit": "ms",
            "value": 0.097084
          },
          {
            "name": "tokenizer/nested/50 levels",
            "unit": "ms",
            "value": 0.232751
          },
          {
            "name": "tokenizer/nested/100 levels",
            "unit": "ms",
            "value": 0.3940835
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "unit": "ms",
            "value": 0.389751
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "unit": "ms",
            "value": 3.743542
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "unit": "ms",
            "value": 38.4215
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "unit": "ms",
            "value": 0.034167
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "unit": "ms",
            "value": 0.035542
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "unit": "ms",
            "value": 0.087001
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "unit": "ms",
            "value": 14.94304
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "unit": "ms",
            "value": 22.82133
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "unit": "ms",
            "value": 15.9354
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "unit": "ms",
            "value": 17.46025
          },
          {
            "name": "parser/flat/10 elements",
            "unit": "ms",
            "value": 0.143792
          },
          {
            "name": "parser/flat/100 elements",
            "unit": "ms",
            "value": 1.168
          },
          {
            "name": "parser/flat/1000 elements",
            "unit": "ms",
            "value": 11.42721
          },
          {
            "name": "parser/nested/Depth 5",
            "unit": "ms",
            "value": 0.160292
          },
          {
            "name": "parser/nested/Depth 10",
            "unit": "ms",
            "value": 0.3117295
          },
          {
            "name": "parser/nested/Depth 20",
            "unit": "ms",
            "value": 0.6153125
          },
          {
            "name": "parser/sugar/Single quote expr",
            "unit": "ms",
            "value": 0.192917
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "unit": "ms",
            "value": 1.948751
          },
          {
            "name": "parser/nulls/Few NULLs",
            "unit": "ms",
            "value": 0.102542
          },
          {
            "name": "parser/nulls/100 NULLs",
            "unit": "ms",
            "value": 1.199501
          },
          {
            "name": "parser/real/fibonacci.arl",
            "unit": "ms",
            "value": 7.631583
          },
          {
            "name": "parser/real/quicksort.arl",
            "unit": "ms",
            "value": 11.34546
          },
          {
            "name": "parser/real/graph-paths.arl",
            "unit": "ms",
            "value": 9.035688
          },
          {
            "name": "parser/real/macro-examples.arl",
            "unit": "ms",
            "value": 10.33417
          },
          {
            "name": "macro/simple/Simple macro",
            "unit": "ms",
            "value": 0.5292085
          },
          {
            "name": "macro/complex/Complex macro",
            "unit": "ms",
            "value": 0.902959
          },
          {
            "name": "macro/nested/Nested macros",
            "unit": "ms",
            "value": 1.875146
          },
          {
            "name": "macro/hygiene/With hygiene",
            "unit": "ms",
            "value": 1.341938
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "unit": "ms",
            "value": 6.715333
          },
          {
            "name": "macro/real/fibonacci.arl",
            "unit": "ms",
            "value": 82.81719
          },
          {
            "name": "macro/real/quicksort.arl",
            "unit": "ms",
            "value": 114.1342
          },
          {
            "name": "macro/real/graph-paths.arl",
            "unit": "ms",
            "value": 44.12277
          },
          {
            "name": "macro/real/macro-examples.arl",
            "unit": "ms",
            "value": 36.54267
          },
          {
            "name": "eval/arithmetic/Single add",
            "unit": "ms",
            "value": 0.3894795
          },
          {
            "name": "eval/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.774938
          },
          {
            "name": "eval/arithmetic/Many adds",
            "unit": "ms",
            "value": 1.952021
          },
          {
            "name": "eval/calls/1 arg",
            "unit": "ms",
            "value": 0.315917
          },
          {
            "name": "eval/calls/5 args",
            "unit": "ms",
            "value": 0.643063
          },
          {
            "name": "eval/calls/10 args",
            "unit": "ms",
            "value": 1.018334
          },
          {
            "name": "eval/special/if",
            "unit": "ms",
            "value": 0.391333
          },
          {
            "name": "eval/special/define",
            "unit": "ms",
            "value": 0.397584
          },
          {
            "name": "eval/special/lambda",
            "unit": "ms",
            "value": 0.6397505
          },
          {
            "name": "eval/special/begin",
            "unit": "ms",
            "value": 0.4685005
          },
          {
            "name": "eval/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 4.000459
          },
          {
            "name": "eval/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 9.604396
          },
          {
            "name": "eval/recursive/factorial(100)",
            "unit": "ms",
            "value": 3.09575
          },
          {
            "name": "eval/recursive/factorial(500)",
            "unit": "ms",
            "value": 13.51606
          },
          {
            "name": "eval/closures/Create closure",
            "unit": "ms",
            "value": 0.274751
          },
          {
            "name": "eval/closures/Call closure",
            "unit": "ms",
            "value": 0.2932715
          },
          {
            "name": "eval/real/fibonacci.arl",
            "unit": "ms",
            "value": 150.8911
          },
          {
            "name": "eval/real/quicksort.arl",
            "unit": "ms",
            "value": 186.0062
          },
          {
            "name": "eval/real/graph-paths.arl",
            "unit": "ms",
            "value": 70.9599
          },
          {
            "name": "eval/real/macro-examples.arl",
            "unit": "ms",
            "value": 211.9286
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "unit": "ms",
            "value": 0.3306255
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "unit": "ms",
            "value": 0.3977295
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "unit": "ms",
            "value": 0.3197295
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "unit": "ms",
            "value": 0.322896
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "unit": "ms",
            "value": 0.3065215
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "unit": "ms",
            "value": 0.340709
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "unit": "ms",
            "value": 0.507646
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "unit": "ms",
            "value": 0.5097715
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "unit": "ms",
            "value": 1.496125
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "unit": "ms",
            "value": 11.26648
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "unit": "ms",
            "value": 0.5068545
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "unit": "ms",
            "value": 1.319313
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "unit": "ms",
            "value": 0.5887505
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "unit": "ms",
            "value": 1.436396
          },
          {
            "name": "stdlib/compose/Single function",
            "unit": "ms",
            "value": 0.327542
          },
          {
            "name": "stdlib/compose/Two composed",
            "unit": "ms",
            "value": 0.456896
          },
          {
            "name": "stdlib/compose/Three composed",
            "unit": "ms",
            "value": 0.5914165
          },
          {
            "name": "stdlib/strings/str (2 args)",
            "unit": "ms",
            "value": 0.824542
          },
          {
            "name": "stdlib/strings/str (5 args)",
            "unit": "ms",
            "value": 1.615959
          },
          {
            "name": "stdlib/strings/str (10 args)",
            "unit": "ms",
            "value": 2.751355
          },
          {
            "name": "stdlib/predicates/null?",
            "unit": "ms",
            "value": 0.258271
          },
          {
            "name": "stdlib/predicates/list?",
            "unit": "ms",
            "value": 0.570938
          },
          {
            "name": "stdlib/predicates/number?",
            "unit": "ms",
            "value": 0.308459
          },
          {
            "name": "stdlib/predicates/string?",
            "unit": "ms",
            "value": 0.279583
          },
          {
            "name": "stdlib/construction/cons (single)",
            "unit": "ms",
            "value": 0.588042
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "unit": "ms",
            "value": 0.959375
          },
          {
            "name": "stdlib/construction/append (large)",
            "unit": "ms",
            "value": 1.280334
          },
          {
            "name": "stdlib/construction/range (10)",
            "unit": "ms",
            "value": 0.496646
          },
          {
            "name": "stdlib/construction/range (100)",
            "unit": "ms",
            "value": 0.6473755
          },
          {
            "name": "stdlib/nested/map then filter",
            "unit": "ms",
            "value": 0.776854
          },
          {
            "name": "stdlib/nested/filter then map",
            "unit": "ms",
            "value": 0.7312085
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "unit": "ms",
            "value": 1.103125
          },
          {
            "name": "interop/calls/mean positional",
            "unit": "ms",
            "value": 1.091771
          },
          {
            "name": "interop/calls/mean named",
            "unit": "ms",
            "value": 1.125709
          },
          {
            "name": "interop/calls/seq positional",
            "unit": "ms",
            "value": 0.5007295
          },
          {
            "name": "interop/calls/seq named",
            "unit": "ms",
            "value": 0.573896
          },
          {
            "name": "interop/objects/vector",
            "unit": "ms",
            "value": 0.9588125
          },
          {
            "name": "interop/objects/list",
            "unit": "ms",
            "value": 0.9801875
          },
          {
            "name": "interop/objects/data.frame",
            "unit": "ms",
            "value": 1.106604
          },
          {
            "name": "interop/objects/formula",
            "unit": "ms",
            "value": 0.3750215
          },
          {
            "name": "modules/import/import binding",
            "unit": "ms",
            "value": 125.4059
          },
          {
            "name": "modules/import/import control",
            "unit": "ms",
            "value": 119.7663
          },
          {
            "name": "modules/load_run/load",
            "unit": "ms",
            "value": 123.1911
          },
          {
            "name": "modules/load_run/run",
            "unit": "ms",
            "value": 125.6083
          },
          {
            "name": "e2e/synthetic/Micro",
            "unit": "ms",
            "value": 119.3232
          },
          {
            "name": "e2e/synthetic/Small",
            "unit": "ms",
            "value": 129.8024
          },
          {
            "name": "e2e/synthetic/Medium",
            "unit": "ms",
            "value": 203.1986
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "unit": "ms",
            "value": 139.6068
          },
          {
            "name": "e2e/strings/1K string",
            "unit": "ms",
            "value": 121.677
          },
          {
            "name": "e2e/strings/10K string",
            "unit": "ms",
            "value": 118.2881
          },
          {
            "name": "e2e/args/50 args",
            "unit": "ms",
            "value": 124.3229
          },
          {
            "name": "e2e/args/100 args",
            "unit": "ms",
            "value": 127.1958
          },
          {
            "name": "e2e/repl/REPL session",
            "unit": "ms",
            "value": 120.3176
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "unit": "ms",
            "value": 279.6071
          },
          {
            "name": "e2e/real/quicksort.arl",
            "unit": "ms",
            "value": 349.5292
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "unit": "ms",
            "value": 233.4186
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "unit": "ms",
            "value": 356.1974
          }
        ]
      },
      {
        "commit": {
          "author": {
            "username": "William Brannon"
          },
          "committer": {
            "username": "William Brannon"
          },
          "id": "e3c7200",
          "message": "Extract inline R code from publish-results.sh to separate script",
          "timestamp": "2026-02-15T00:24:40Z",
          "url": "https://github.com/wwbrannon/arl/commit/e3c7200"
        },
        "date": 1771126477000,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "unit": "ms",
            "value": 0.03603916
          },
          {
            "name": "tokenizer/strings/100 chars",
            "unit": "ms",
            "value": 0.05075801
          },
          {
            "name": "tokenizer/strings/1K chars",
            "unit": "ms",
            "value": 0.156784
          },
          {
            "name": "tokenizer/strings/10K chars",
            "unit": "ms",
            "value": 1.228483
          },
          {
            "name": "tokenizer/nested/10 levels",
            "unit": "ms",
            "value": 0.1046322
          },
          {
            "name": "tokenizer/nested/50 levels",
            "unit": "ms",
            "value": 0.2307892
          },
          {
            "name": "tokenizer/nested/100 levels",
            "unit": "ms",
            "value": 0.3841701
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "unit": "ms",
            "value": 0.44526
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "unit": "ms",
            "value": 4.238047
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "unit": "ms",
            "value": 43.26763
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "unit": "ms",
            "value": 0.03890903
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "unit": "ms",
            "value": 0.03919587
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "unit": "ms",
            "value": 0.09926106
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "unit": "ms",
            "value": 17.2436
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "unit": "ms",
            "value": 26.58307
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "unit": "ms",
            "value": 18.63356
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "unit": "ms",
            "value": 19.69533
          },
          {
            "name": "parser/flat/10 elements",
            "unit": "ms",
            "value": 0.1318969
          },
          {
            "name": "parser/flat/100 elements",
            "unit": "ms",
            "value": 1.039698
          },
          {
            "name": "parser/flat/1000 elements",
            "unit": "ms",
            "value": 10.50022
          },
          {
            "name": "parser/nested/Depth 5",
            "unit": "ms",
            "value": 0.1480512
          },
          {
            "name": "parser/nested/Depth 10",
            "unit": "ms",
            "value": 0.2822235
          },
          {
            "name": "parser/nested/Depth 20",
            "unit": "ms",
            "value": 0.557231
          },
          {
            "name": "parser/sugar/Single quote expr",
            "unit": "ms",
            "value": 0.172569
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "unit": "ms",
            "value": 1.716773
          },
          {
            "name": "parser/nulls/Few NULLs",
            "unit": "ms",
            "value": 0.09368511
          },
          {
            "name": "parser/nulls/100 NULLs",
            "unit": "ms",
            "value": 1.078075
          },
          {
            "name": "parser/real/fibonacci.arl",
            "unit": "ms",
            "value": 6.784598
          },
          {
            "name": "parser/real/quicksort.arl",
            "unit": "ms",
            "value": 9.89125
          },
          {
            "name": "parser/real/graph-paths.arl",
            "unit": "ms",
            "value": 7.971876
          },
          {
            "name": "parser/real/macro-examples.arl",
            "unit": "ms",
            "value": 9.201835
          },
          {
            "name": "macro/simple/Simple macro",
            "unit": "ms",
            "value": 0.4848249
          },
          {
            "name": "macro/complex/Complex macro",
            "unit": "ms",
            "value": 0.8279951
          },
          {
            "name": "macro/nested/Nested macros",
            "unit": "ms",
            "value": 1.686063
          },
          {
            "name": "macro/hygiene/With hygiene",
            "unit": "ms",
            "value": 1.161469
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "unit": "ms",
            "value": 5.862016
          },
          {
            "name": "macro/real/fibonacci.arl",
            "unit": "ms",
            "value": 75.5424
          },
          {
            "name": "macro/real/quicksort.arl",
            "unit": "ms",
            "value": 107.3313
          },
          {
            "name": "macro/real/graph-paths.arl",
            "unit": "ms",
            "value": 41.82449
          },
          {
            "name": "macro/real/macro-examples.arl",
            "unit": "ms",
            "value": 35.61912
          },
          {
            "name": "compile/arithmetic/Single add",
            "unit": "ms",
            "value": 0.056908
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.138498
          },
          {
            "name": "compile/arithmetic/Many adds",
            "unit": "ms",
            "value": 0.386712
          },
          {
            "name": "compile/calls/1 arg",
            "unit": "ms",
            "value": 0.04350091
          },
          {
            "name": "compile/calls/5 args",
            "unit": "ms",
            "value": 0.07884321
          },
          {
            "name": "compile/calls/10 args",
            "unit": "ms",
            "value": 0.1225695
          },
          {
            "name": "compile/special/if",
            "unit": "ms",
            "value": 0.04231208
          },
          {
            "name": "compile/special/define",
            "unit": "ms",
            "value": 0.050348
          },
          {
            "name": "compile/special/lambda",
            "unit": "ms",
            "value": 0.08583348
          },
          {
            "name": "compile/special/begin",
            "unit": "ms",
            "value": 0.05083997
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 0.04575611
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 0.04391116
          },
          {
            "name": "compile/recursive/factorial(100)",
            "unit": "ms",
            "value": 0.04370604
          },
          {
            "name": "compile/recursive/factorial(500)",
            "unit": "ms",
            "value": 0.04368555
          },
          {
            "name": "compile/closures/Create closure",
            "unit": "ms",
            "value": 0.03505498
          },
          {
            "name": "compile/real/fibonacci.arl",
            "unit": "ms",
            "value": 45.5
          },
          {
            "name": "compile/real/quicksort.arl",
            "unit": "ms",
            "value": 43
          },
          {
            "name": "compile/real/graph-paths.arl",
            "unit": "ms",
            "value": 46
          },
          {
            "name": "compile/real/macro-examples.arl",
            "unit": "ms",
            "value": 8
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "unit": "ms",
            "value": 0.01447299
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.01443201
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "unit": "ms",
            "value": 0.01514948
          },
          {
            "name": "r-eval/calls/1 arg",
            "unit": "ms",
            "value": 0.01484202
          },
          {
            "name": "r-eval/calls/5 args",
            "unit": "ms",
            "value": 0.0470269
          },
          {
            "name": "r-eval/calls/10 args",
            "unit": "ms",
            "value": 0.08626399
          },
          {
            "name": "r-eval/special/if",
            "unit": "ms",
            "value": 0.01461653
          },
          {
            "name": "r-eval/special/define",
            "unit": "ms",
            "value": 0.02025417
          },
          {
            "name": "r-eval/special/lambda",
            "unit": "ms",
            "value": 0.01656392
          },
          {
            "name": "r-eval/special/begin",
            "unit": "ms",
            "value": 0.01566205
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 3.365198
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 9.167415
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "unit": "ms",
            "value": 2.53052
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "unit": "ms",
            "value": 14.2936
          },
          {
            "name": "r-eval/closures/Create closure",
            "unit": "ms",
            "value": 0.02431287
          },
          {
            "name": "r-eval/closures/Call closure",
            "unit": "ms",
            "value": 0.04417752
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "unit": "ms",
            "value": 63.5
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "unit": "ms",
            "value": 65
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "unit": "ms",
            "value": 21.5
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "unit": "ms",
            "value": 43
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "unit": "ms",
            "value": 0.3226085
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "unit": "ms",
            "value": 0.3806235
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "unit": "ms",
            "value": 0.3089554
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "unit": "ms",
            "value": 0.3041381
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "unit": "ms",
            "value": 0.3082381
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "unit": "ms",
            "value": 0.3356669
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "unit": "ms",
            "value": 0.5012661
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "unit": "ms",
            "value": 0.548252
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "unit": "ms",
            "value": 1.465156
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "unit": "ms",
            "value": 13.24739
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "unit": "ms",
            "value": 0.476625
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "unit": "ms",
            "value": 1.407817
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "unit": "ms",
            "value": 0.5711709
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "unit": "ms",
            "value": 1.325796
          },
          {
            "name": "stdlib/compose/Single function",
            "unit": "ms",
            "value": 0.3126867
          },
          {
            "name": "stdlib/compose/Two composed",
            "unit": "ms",
            "value": 0.427179
          },
          {
            "name": "stdlib/compose/Three composed",
            "unit": "ms",
            "value": 0.5476575
          },
          {
            "name": "stdlib/strings/str (2 args)",
            "unit": "ms",
            "value": 0.702822
          },
          {
            "name": "stdlib/strings/str (5 args)",
            "unit": "ms",
            "value": 1.344144
          },
          {
            "name": "stdlib/strings/str (10 args)",
            "unit": "ms",
            "value": 2.413486
          },
          {
            "name": "stdlib/predicates/null?",
            "unit": "ms",
            "value": 0.242351
          },
          {
            "name": "stdlib/predicates/list?",
            "unit": "ms",
            "value": 0.552393
          },
          {
            "name": "stdlib/predicates/number?",
            "unit": "ms",
            "value": 0.2921661
          },
          {
            "name": "stdlib/predicates/string?",
            "unit": "ms",
            "value": 0.2589561
          },
          {
            "name": "stdlib/construction/cons (single)",
            "unit": "ms",
            "value": 0.5638935
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "unit": "ms",
            "value": 0.884206
          },
          {
            "name": "stdlib/construction/append (large)",
            "unit": "ms",
            "value": 1.161243
          },
          {
            "name": "stdlib/construction/range (10)",
            "unit": "ms",
            "value": 0.4483557
          },
          {
            "name": "stdlib/construction/range (100)",
            "unit": "ms",
            "value": 0.5908511
          },
          {
            "name": "stdlib/nested/map then filter",
            "unit": "ms",
            "value": 0.7155321
          },
          {
            "name": "stdlib/nested/filter then map",
            "unit": "ms",
            "value": 0.6764999
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "unit": "ms",
            "value": 1.025676
          },
          {
            "name": "interop/calls/mean positional",
            "unit": "ms",
            "value": 1.061182
          },
          {
            "name": "interop/calls/mean named",
            "unit": "ms",
            "value": 1.084204
          },
          {
            "name": "interop/calls/seq positional",
            "unit": "ms",
            "value": 0.467072
          },
          {
            "name": "interop/calls/seq named",
            "unit": "ms",
            "value": 0.533041
          },
          {
            "name": "interop/objects/vector",
            "unit": "ms",
            "value": 0.9383464
          },
          {
            "name": "interop/objects/list",
            "unit": "ms",
            "value": 0.9550541
          },
          {
            "name": "interop/objects/data.frame",
            "unit": "ms",
            "value": 1.034881
          },
          {
            "name": "interop/objects/formula",
            "unit": "ms",
            "value": 0.362481
          },
          {
            "name": "modules/import/import binding",
            "unit": "ms",
            "value": 78.98062
          },
          {
            "name": "modules/import/import control",
            "unit": "ms",
            "value": 86.78154
          },
          {
            "name": "modules/load_run/load",
            "unit": "ms",
            "value": 87.01936
          },
          {
            "name": "modules/load_run/run",
            "unit": "ms",
            "value": 83.66109
          },
          {
            "name": "e2e/synthetic/Micro",
            "unit": "ms",
            "value": 81.91663
          },
          {
            "name": "e2e/synthetic/Small",
            "unit": "ms",
            "value": 86.13407
          },
          {
            "name": "e2e/synthetic/Medium",
            "unit": "ms",
            "value": 156.5173
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "unit": "ms",
            "value": 97.87005
          },
          {
            "name": "e2e/strings/1K string",
            "unit": "ms",
            "value": 82.91551
          },
          {
            "name": "e2e/strings/10K string",
            "unit": "ms",
            "value": 79.61831
          },
          {
            "name": "e2e/args/50 args",
            "unit": "ms",
            "value": 86.15791
          },
          {
            "name": "e2e/args/100 args",
            "unit": "ms",
            "value": 89.79486
          },
          {
            "name": "e2e/repl/REPL session",
            "unit": "ms",
            "value": 79.8573
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "unit": "ms",
            "value": 253.2088
          },
          {
            "name": "e2e/real/quicksort.arl",
            "unit": "ms",
            "value": 286.8695
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "unit": "ms",
            "value": 196.5987
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "unit": "ms",
            "value": 290.7508
          }
        ]
      },
      {
        "commit": {
          "author": {
            "username": "William Brannon"
          },
          "committer": {
            "username": "William Brannon"
          },
          "id": "d858dfa",
          "message": "Add missing imports to examples and fix benchmark string ops",
          "timestamp": "2026-02-19T02:57:18Z",
          "url": "https://github.com/wwbrannon/arl/commit/d858dfa"
        },
        "date": 1771472487000,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "unit": "ms",
            "value": 0.0357111
          },
          {
            "name": "tokenizer/strings/100 chars",
            "unit": "ms",
            "value": 0.05026627
          },
          {
            "name": "tokenizer/strings/1K chars",
            "unit": "ms",
            "value": 0.1562512
          },
          {
            "name": "tokenizer/strings/10K chars",
            "unit": "ms",
            "value": 1.224711
          },
          {
            "name": "tokenizer/nested/10 levels",
            "unit": "ms",
            "value": 0.1048371
          },
          {
            "name": "tokenizer/nested/50 levels",
            "unit": "ms",
            "value": 0.2292721
          },
          {
            "name": "tokenizer/nested/100 levels",
            "unit": "ms",
            "value": 0.3853999
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "unit": "ms",
            "value": 0.4463466
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "unit": "ms",
            "value": 4.235833
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "unit": "ms",
            "value": 42.14659
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "unit": "ms",
            "value": 0.03579259
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "unit": "ms",
            "value": 0.03554719
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "unit": "ms",
            "value": 0.09639096
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "unit": "ms",
            "value": 16.78786
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "unit": "ms",
            "value": 25.27832
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "unit": "ms",
            "value": 18.0022
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "unit": "ms",
            "value": 18.7279
          },
          {
            "name": "parser/flat/10 elements",
            "unit": "ms",
            "value": 0.132143
          },
          {
            "name": "parser/flat/100 elements",
            "unit": "ms",
            "value": 1.030699
          },
          {
            "name": "parser/flat/1000 elements",
            "unit": "ms",
            "value": 10.0721
          },
          {
            "name": "parser/nested/Depth 5",
            "unit": "ms",
            "value": 0.1550624
          },
          {
            "name": "parser/nested/Depth 10",
            "unit": "ms",
            "value": 0.2957331
          },
          {
            "name": "parser/nested/Depth 20",
            "unit": "ms",
            "value": 0.5826307
          },
          {
            "name": "parser/sugar/Single quote expr",
            "unit": "ms",
            "value": 0.1780628
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "unit": "ms",
            "value": 1.773968
          },
          {
            "name": "parser/nulls/Few NULLs",
            "unit": "ms",
            "value": 0.09331619
          },
          {
            "name": "parser/nulls/100 NULLs",
            "unit": "ms",
            "value": 1.049846
          },
          {
            "name": "parser/real/fibonacci.arl",
            "unit": "ms",
            "value": 7.147243
          },
          {
            "name": "parser/real/quicksort.arl",
            "unit": "ms",
            "value": 10.32208
          },
          {
            "name": "parser/real/graph-paths.arl",
            "unit": "ms",
            "value": 8.244731
          },
          {
            "name": "parser/real/macro-examples.arl",
            "unit": "ms",
            "value": 9.180597
          },
          {
            "name": "macro/simple/Simple macro",
            "unit": "ms",
            "value": 0.5097119
          },
          {
            "name": "macro/complex/Complex macro",
            "unit": "ms",
            "value": 0.8358057
          },
          {
            "name": "macro/nested/Nested macros",
            "unit": "ms",
            "value": 1.791208
          },
          {
            "name": "macro/hygiene/With hygiene",
            "unit": "ms",
            "value": 1.069567
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "unit": "ms",
            "value": 5.370098
          },
          {
            "name": "macro/real/fibonacci.arl",
            "unit": "ms",
            "value": 71.52587
          },
          {
            "name": "macro/real/quicksort.arl",
            "unit": "ms",
            "value": 100.107
          },
          {
            "name": "macro/real/graph-paths.arl",
            "unit": "ms",
            "value": 29.28573
          },
          {
            "name": "macro/real/macro-examples.arl",
            "unit": "ms",
            "value": 35.43948
          },
          {
            "name": "compile/arithmetic/Single add",
            "unit": "ms",
            "value": 0.05998276
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.1460623
          },
          {
            "name": "compile/arithmetic/Many adds",
            "unit": "ms",
            "value": 0.4055719
          },
          {
            "name": "compile/calls/1 arg",
            "unit": "ms",
            "value": 0.04546903
          },
          {
            "name": "compile/calls/5 args",
            "unit": "ms",
            "value": 0.08105719
          },
          {
            "name": "compile/calls/10 args",
            "unit": "ms",
            "value": 0.1261979
          },
          {
            "name": "compile/special/if",
            "unit": "ms",
            "value": 0.05592406
          },
          {
            "name": "compile/special/define",
            "unit": "ms",
            "value": 0.05707238
          },
          {
            "name": "compile/special/lambda",
            "unit": "ms",
            "value": 0.09274203
          },
          {
            "name": "compile/special/begin",
            "unit": "ms",
            "value": 0.05309517
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 0.04526367
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 0.04432071
          },
          {
            "name": "compile/recursive/factorial(100)",
            "unit": "ms",
            "value": 0.04497729
          },
          {
            "name": "compile/recursive/factorial(500)",
            "unit": "ms",
            "value": 0.044649
          },
          {
            "name": "compile/closures/Create closure",
            "unit": "ms",
            "value": 0.05928613
          },
          {
            "name": "compile/real/fibonacci.arl",
            "unit": "ms",
            "value": 8.5
          },
          {
            "name": "compile/real/quicksort.arl",
            "unit": "ms",
            "value": 12
          },
          {
            "name": "compile/real/graph-paths.arl",
            "unit": "ms",
            "value": 25
          },
          {
            "name": "compile/real/macro-examples.arl",
            "unit": "ms",
            "value": 28
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "unit": "ms",
            "value": 0.01525227
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "unit": "ms",
            "value": 0.01533376
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "unit": "ms",
            "value": 0.02706004
          },
          {
            "name": "r-eval/calls/1 arg",
            "unit": "ms",
            "value": 0.01484202
          },
          {
            "name": "r-eval/calls/5 args",
            "unit": "ms",
            "value": 0.0264449
          },
          {
            "name": "r-eval/calls/10 args",
            "unit": "ms",
            "value": 0.04005712
          },
          {
            "name": "r-eval/special/if",
            "unit": "ms",
            "value": 0.01394004
          },
          {
            "name": "r-eval/special/define",
            "unit": "ms",
            "value": 0.01722015
          },
          {
            "name": "r-eval/special/lambda",
            "unit": "ms",
            "value": 0.0159489
          },
          {
            "name": "r-eval/special/begin",
            "unit": "ms",
            "value": 0.01406344
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "unit": "ms",
            "value": 0.9430617
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "unit": "ms",
            "value": 2.44524
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "unit": "ms",
            "value": 0.7414031
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "unit": "ms",
            "value": 3.640759
          },
          {
            "name": "r-eval/closures/Create closure",
            "unit": "ms",
            "value": 0.02152519
          },
          {
            "name": "r-eval/closures/Call closure",
            "unit": "ms",
            "value": 0.03234902
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "unit": "ms",
            "value": 71
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "unit": "ms",
            "value": 85
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "unit": "ms",
            "value": 61
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "unit": "ms",
            "value": 82
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "unit": "ms",
            "value": 0.3146753
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "unit": "ms",
            "value": 0.3264213
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "unit": "ms",
            "value": 0.3150029
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "unit": "ms",
            "value": 0.3193694
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "unit": "ms",
            "value": 0.3167456
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "unit": "ms",
            "value": 0.3337401
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "unit": "ms",
            "value": 0.4166625
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "unit": "ms",
            "value": 0.4371831
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "unit": "ms",
            "value": 0.8042972
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "unit": "ms",
            "value": 4.51863
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "unit": "ms",
            "value": 0.4257851
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "unit": "ms",
            "value": 0.6601
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "unit": "ms",
            "value": 0.5004667
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "unit": "ms",
            "value": 0.797614
          },
          {
            "name": "stdlib/compose/Single function",
            "unit": "ms",
            "value": 0.3293531
          },
          {
            "name": "stdlib/compose/Two composed",
            "unit": "ms",
            "value": 0.4461622
          },
          {
            "name": "stdlib/compose/Three composed",
            "unit": "ms",
            "value": 0.5604702
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "unit": "ms",
            "value": 0.3517801
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "unit": "ms",
            "value": 0.4488272
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "unit": "ms",
            "value": 0.6301289
          },
          {
            "name": "stdlib/predicates/null?",
            "unit": "ms",
            "value": 0.270969
          },
          {
            "name": "stdlib/predicates/list?",
            "unit": "ms",
            "value": 0.5788379
          },
          {
            "name": "stdlib/predicates/number?",
            "unit": "ms",
            "value": 0.3209072
          },
          {
            "name": "stdlib/predicates/string?",
            "unit": "ms",
            "value": 0.2890707
          },
          {
            "name": "stdlib/construction/cons (single)",
            "unit": "ms",
            "value": 0.5826307
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "unit": "ms",
            "value": 0.8180731
          },
          {
            "name": "stdlib/construction/append (large)",
            "unit": "ms",
            "value": 0.9839181
          },
          {
            "name": "stdlib/construction/range (10)",
            "unit": "ms",
            "value": 0.4480686
          },
          {
            "name": "stdlib/construction/range (100)",
            "unit": "ms",
            "value": 0.542348
          },
          {
            "name": "stdlib/nested/map then filter",
            "unit": "ms",
            "value": 0.6658605
          },
          {
            "name": "stdlib/nested/filter then map",
            "unit": "ms",
            "value": 0.6495425
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "unit": "ms",
            "value": 0.9544184
          },
          {
            "name": "interop/calls/mean positional",
            "unit": "ms",
            "value": 1.073728
          },
          {
            "name": "interop/calls/mean named",
            "unit": "ms",
            "value": 1.103044
          },
          {
            "name": "interop/calls/seq positional",
            "unit": "ms",
            "value": 0.488597
          },
          {
            "name": "interop/calls/seq named",
            "unit": "ms",
            "value": 0.5500149
          },
          {
            "name": "interop/objects/vector",
            "unit": "ms",
            "value": 0.9553409
          },
          {
            "name": "interop/objects/list",
            "unit": "ms",
            "value": 0.9609582
          },
          {
            "name": "interop/objects/data.frame",
            "unit": "ms",
            "value": 1.064647
          },
          {
            "name": "interop/objects/formula",
            "unit": "ms",
            "value": 0.4017181
          },
          {
            "name": "modules/import/import binding",
            "unit": "ms",
            "value": 133.7227
          },
          {
            "name": "modules/import/import control",
            "unit": "ms",
            "value": 149.8729
          },
          {
            "name": "modules/load_run/load",
            "unit": "ms",
            "value": 146.9071
          },
          {
            "name": "modules/load_run/run",
            "unit": "ms",
            "value": 144.3048
          },
          {
            "name": "e2e/synthetic/Micro",
            "unit": "ms",
            "value": 158.9605
          },
          {
            "name": "e2e/synthetic/Small",
            "unit": "ms",
            "value": 130.0033
          },
          {
            "name": "e2e/synthetic/Medium",
            "unit": "ms",
            "value": 219.4662
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "unit": "ms",
            "value": 161.9325
          },
          {
            "name": "e2e/strings/1K string",
            "unit": "ms",
            "value": 150.0846
          },
          {
            "name": "e2e/strings/10K string",
            "unit": "ms",
            "value": 141.1193
          },
          {
            "name": "e2e/args/50 args",
            "unit": "ms",
            "value": 171.0478
          },
          {
            "name": "e2e/args/100 args",
            "unit": "ms",
            "value": 162.6197
          },
          {
            "name": "e2e/repl/REPL session",
            "unit": "ms",
            "value": 138.2831
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "unit": "ms",
            "value": 304.0734
          },
          {
            "name": "e2e/real/quicksort.arl",
            "unit": "ms",
            "value": 385.0525
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "unit": "ms",
            "value": 333.0463
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "unit": "ms",
            "value": 354.3437
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "9ca24ae1298f150ad063dc19623f17a4b91707c1",
          "message": "Fix CI failures across all three default workflows\n\n- Add devtools to coverage and benchmarks workflow dependencies\n- Replace %||% with if/else in module-cache.R for R < 4.4 compat\n- Normalize file paths in CoverageTracker for Windows backslash handling\n- Fix get_summary() to split on last colon (Windows drive letters)\n- Fix directory-list test to accept Windows drive-letter paths\n\nCo-Authored-By: Claude Opus 4.6 <noreply@anthropic.com>",
          "timestamp": "2026-02-19T17:14:06Z",
          "tree_id": "e588e28dd10d858a8146e608119f71ff0c9cf4a2",
          "url": "https://github.com/wwbrannon/arl/commit/9ca24ae1298f150ad063dc19623f17a4b91707c1"
        },
        "date": 1771521858572,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04552607,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06691611,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2562971,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.384586,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08139305,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2618721,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4853066,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2016891,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.683171,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.2896,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04451408,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.0453851,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1142646,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.01327,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.599161,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.593627,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.815491,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2032621,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.589475,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.72789,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2330581,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4477156,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.874302,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2726821,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.687265,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1446321,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.577451,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.71583,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.52025,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.34778,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 13.97721,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8286266,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.338304,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.959116,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.760797,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.578079,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 91.48536,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 126.0305,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.07177,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 30.33341,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08805108,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2147231,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6025165,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.06475655,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1190091,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1842261,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08115708,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08492009,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1496311,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07777108,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.06838358,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.06513257,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.06842404,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.06486656,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05360105,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 13.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 18,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 27.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02238702,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02300355,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03724004,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02388511,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.0732725,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07201557,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02260756,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.04490954,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02776756,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02348953,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.8318,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.596036,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 2.016858,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 9.36951,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03088801,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.04849106,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 115,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 135.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 104,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 166.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3733315,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.3927525,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3751201,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3780556,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3755651,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4063231,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5368285,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5168706,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.118391,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 7.053935,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5015166,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.9112356,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.57506,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.0757,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4187316,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.537204,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6507071,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5032656,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6604051,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9136156,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3735971,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6324381,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4102705,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.3980426,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.643303,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8858831,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.150265,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.560337,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6909221,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7129486,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6823911,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9600476,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.027439,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.067559,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5846831,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.689254,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9019431,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9176026,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.174334,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.44759,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 194.8873,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 198.6889,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 200.2782,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 204.3466,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 176.3509,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 218.481,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 224.6024,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 187.1043,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 185.5296,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 209.7796,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 194.4022,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 204.7213,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 206.4208,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 544.6411,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 458.7212,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 357.6149,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 664.3367,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "173589a3bfd30bac6d2b50998c9e6e7485c7b98e",
          "message": "Fix norm_path to resolve symlinks for non-existent files\n\nOn macOS, normalizePath only resolves /var -> /private/var when the\nfile exists. Since tests call norm_path before writeLines, normalize\nthe parent directory (which exists) and append the basename.\n\nCo-Authored-By: Claude Opus 4.6 <noreply@anthropic.com>",
          "timestamp": "2026-02-19T18:16:16Z",
          "tree_id": "64fd0593b27f18b40697771b29d1470f4ae2b909",
          "url": "https://github.com/wwbrannon/arl/commit/173589a3bfd30bac6d2b50998c9e6e7485c7b98e"
        },
        "date": 1771526182697,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04659605,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06689411,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2580391,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.373228,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08175103,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2608286,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4832616,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.19951,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.671539,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.31326,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04492304,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04573504,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1146631,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.946763,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.551172,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.581916,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.79718,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.202255,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.576389,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.56363,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2333031,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.445556,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.866437,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2713031,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.686829,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1428751,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.573618,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.7028,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.46795,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.34407,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 13.92207,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.836331,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.352524,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.984977,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.762249,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.696119,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 93.81252,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 128.5158,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.90393,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.34581,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.0901671,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2181795,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6035551,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.06399408,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1184501,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1819574,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08083007,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.0853985,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1498431,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.0752901,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.0642091,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.06694498,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.06463006,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.06770052,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05402509,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 15,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 18.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.03776007,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02464053,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02315309,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02467103,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.07281511,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.107169,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.03772008,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02951006,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02686511,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03805105,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 2.987271,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.958006,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 2.259251,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 10.69411,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03113807,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05001255,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 104,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 121,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 89,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 148.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3711336,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.3943761,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3781621,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3776806,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3788981,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4059426,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5359185,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5146646,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.106718,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 7.028204,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5001281,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.9040916,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5796901,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.734507,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4158315,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5358536,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6475911,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5004631,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6582461,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9120865,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3766335,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6348626,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4092845,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4007836,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6404885,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.894163,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.147468,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5584206,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.690937,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7091051,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6833231,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9625451,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.036683,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.071552,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5881761,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6906711,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9016619,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.922275,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.1707,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4482261,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 259.6345,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 255.4106,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 250.567,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 266.0209,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 275.5572,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 279.5953,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 283.3694,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 259.6573,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 268.5144,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 242.4043,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 269.9688,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 259.238,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 275.9197,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 587.2681,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 481.7765,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 402.705,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 688.3849,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "bcc35b3a1d0c994e345ac9984c150603cbb00aa5",
          "message": "Add disable toggles for 6 compiler optimizations and disable_optimizations master switch\n\nConstant folding previously masked a runtime bug (variadic_eq NaN handling).\nThe same pattern applies to other optimizations that bypass runtime code paths.\nAdd individual enable_* fields for dead code elimination, strength reduction,\nidentity elimination, truthiness optimization, begin simplification, and\nboolean flattening. Add disable_optimizations Engine parameter (with R option\nand env var support) that turns all optimizations off at once for testing.\n\nCo-Authored-By: Claude Opus 4.6 <noreply@anthropic.com>",
          "timestamp": "2026-02-20T12:53:28-05:00",
          "tree_id": "3a2bf6ca8c688fac8f8ce16346c175bf9b0edb21",
          "url": "https://github.com/wwbrannon/arl/commit/bcc35b3a1d0c994e345ac9984c150603cbb00aa5"
        },
        "date": 1771611938267,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.05544408,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.07757958,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2599951,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.374762,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08374604,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2684201,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4945011,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2038651,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.681985,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.02101,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04623609,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04737359,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1001215,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.90468,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.489317,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.510787,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.715982,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2097861,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.615361,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.10017,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2384495,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4544971,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8907301,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2772521,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.729302,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1468387,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.597007,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.94377,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.69533,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.42971,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.11719,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8430511,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.359284,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.987588,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.779797,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.933283,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 93.06552,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 131.2674,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.89012,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 30.95639,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09045907,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2198951,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6136536,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07453404,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1241561,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1858716,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08249859,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08876051,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1551791,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07939304,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.06946007,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07326656,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.06981008,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07207959,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.09624963,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 16,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 17.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 33,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 16.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.03945804,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02527208,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02400007,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02523698,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.0557091,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07772504,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02415507,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.03095204,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.04508963,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02570852,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 2.950798,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 5.694141,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 2.228021,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 11.15714,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.06269157,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.06212055,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 104,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 122.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 92.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 147,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.6288771,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.6539841,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.650447,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3980566,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3971701,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4325116,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5603341,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5245426,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.126194,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 7.082734,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5115186,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.9419356,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5874446,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.091489,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4318751,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5491686,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6655706,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.516923,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6714616,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9275235,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3850679,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6513941,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.421671,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.411412,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6676046,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.9088945,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.168047,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5734744,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7067175,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7286681,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6978911,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.981304,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.047813,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.08646,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5988061,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6995185,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9179361,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9377431,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.211363,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.460894,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 211.0345,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 214.3522,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 217.2077,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 223.675,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 184.8979,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 238.0791,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 233.1997,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 206.8311,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 214.7677,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 216.605,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 219.3671,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 213.0191,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 209.4394,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 478.7542,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 600.2644,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 301.0615,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 539.3541,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "4f362864d9bd06ba1060d9eb391395cf75199e5e",
          "message": "Merge pull request #1 from wwbrannon/dependabot/github_actions/actions/upload-artifact-6\n\nBump actions/upload-artifact from 4 to 6",
          "timestamp": "2026-02-20T13:50:46-05:00",
          "tree_id": "14f2276ae0421628570b626c0e744753320b88e8",
          "url": "https://github.com/wwbrannon/arl/commit/4f362864d9bd06ba1060d9eb391395cf75199e5e"
        },
        "date": 1771614055366,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04670804,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06779714,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2586526,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.378233,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08327607,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2683511,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4935361,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2045766,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.703249,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.62315,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04511408,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04599511,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1141221,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.017805,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.677509,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.674845,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.891406,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2060101,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.601189,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.66241,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2374841,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4524551,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8828581,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2748941,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.709958,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1457421,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.597302,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.7524,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.66436,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.4218,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.12721,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8422771,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.356778,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 3.014697,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.810845,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.891688,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 95.04891,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 129.8734,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.99898,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.06837,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09018357,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2197251,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6098431,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.06961502,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1246226,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1879256,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.0812519,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08405256,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1549895,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08106156,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.06909954,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07108296,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.06859808,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07368758,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.06024307,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 22.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 25.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 37.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 31.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02347404,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.0367086,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03787555,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.0407811,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.05068013,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.1184411,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02532208,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02951507,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.04295504,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03773108,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.50292,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.957566,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.202504,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.901619,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03172888,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05183701,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 129,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 166.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 113.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 105.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.4024211,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4219381,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4039241,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4062891,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4046506,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.434321,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.568581,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.565846,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.169158,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 7.28743,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.529258,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.9652666,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.6024045,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.123166,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4423305,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5737606,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6928231,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5365461,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6945111,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9636136,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3996461,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6752301,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4360335,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4252735,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6823785,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.9290436,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.206963,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5880731,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7223231,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.751017,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.7151451,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9826635,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.040703,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.08493,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.603907,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.7080921,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9268445,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.947348,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.221996,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4671265,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 202.4881,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 214.4628,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 218.9748,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 204.4793,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 222.6911,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 189.709,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 380.7119,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 244.0333,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 199.656,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 195.4098,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 221.9792,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 231.6518,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 265.906,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 607.9037,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 732.1448,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 434.9802,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 606.4419,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "0ef6dbc887908b31fc7bb29c1307c82f00771fab",
          "message": "Merge remote-tracking branch 'origin/main'\n\n* origin/main:\n  Bump actions/checkout from 4 to 6\n  Bump actions/upload-artifact from 4 to 6\n  Bump actions/github-script from 7 to 8",
          "timestamp": "2026-02-20T15:43:40-05:00",
          "tree_id": "0a0afb4095071208553b57841b185a042255f3e9",
          "url": "https://github.com/wwbrannon/arl/commit/0ef6dbc887908b31fc7bb29c1307c82f00771fab"
        },
        "date": 1771620777428,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04702806,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06759609,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.258283,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.371709,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08235406,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.259801,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4825321,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2022391,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.672477,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.12749,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04522409,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04611607,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.116348,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.955488,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.539053,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.589635,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.768763,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2028291,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.574443,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.55513,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.231442,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4405036,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.864175,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.269806,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.671497,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1426871,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.566874,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.56732,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.3222,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.15963,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 13.77616,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8190711,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.327677,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.9426,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.778425,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.670653,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 91.7709,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 126.2835,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.59159,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 30.77724,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08945743,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2221751,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6105456,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07072208,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1259255,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1905159,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08040556,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08382712,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1526956,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07774011,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.06985007,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.06915902,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07118809,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.06893405,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05923107,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 14,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 19.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 22.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 14,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02199213,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03264652,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03479014,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02436509,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.07013656,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07237005,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02290757,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02806803,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.04006457,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02422009,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.774456,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 7.09629,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.363979,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 8.240498,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.05494809,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05757809,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 139,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 107.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 78.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 127,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.5229376,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4761295,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.6079455,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4665866,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.5929985,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.6529755,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.6496795,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.6220226,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.897381,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 10.13032,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5140116,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.9404576,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5862306,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.082193,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.424163,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5458106,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.658671,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5086155,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6647881,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9185016,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.379179,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6432571,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.418267,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.408208,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6527096,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8909251,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.154994,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5640291,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.696757,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7237921,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6954391,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9721266,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.03545,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.073866,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.589552,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6926895,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.90972,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.929377,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.201758,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4653891,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 208.5494,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 217.5229,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 205.0862,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 207.9913,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 182.2901,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 228.5261,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 212.3097,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 225.1772,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 212.9913,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 198.203,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 218.2565,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 216.5066,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 196.9482,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 430.6787,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 529.7233,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 294.1236,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 495.622,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "2ebf5489f1765368a084c652ef95cbb398ef77dd",
          "message": "fix codecov upload configuration",
          "timestamp": "2026-02-20T16:45:17-05:00",
          "tree_id": "bcca4e6d174859ff6964e73eb69e521dbdd1fe1e",
          "url": "https://github.com/wwbrannon/arl/commit/2ebf5489f1765368a084c652ef95cbb398ef77dd"
        },
        "date": 1771624463370,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04683807,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06713608,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2591331,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.39377,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08319505,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2634409,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4880001,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.201315,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.669173,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.39219,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04626706,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04736811,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.09914511,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.025567,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.644451,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.661584,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.867878,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2059251,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.60844,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.28514,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2360256,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4505406,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.882771,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2757251,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.712679,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.144781,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.582161,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.94648,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.85969,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.64667,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.2227,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8427121,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.355419,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 3.02761,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.823315,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.862657,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 91.49977,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 129.7766,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.37,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.15645,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08838956,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.219509,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6048931,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.0713981,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1215971,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1846596,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08433254,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08455309,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1551191,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07786509,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07174409,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07047155,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.06950961,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07126806,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.0865066,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 15,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 22,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 13,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 16,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.03587146,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03637816,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02282759,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.03792113,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04621159,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.09941554,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.03703457,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02836308,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02608856,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03360806,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.786987,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 7.409161,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.321084,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.721574,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.05683111,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05879003,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 153.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 113,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 81.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 140.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.451802,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.6354096,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4332281,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.5988016,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4344701,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.6410601,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.6462151,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.8598281,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 2.047508,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 12.54839,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5680191,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 1.58479,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.6758345,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.85592,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.5027021,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5528761,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6678111,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.510472,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6733556,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9237376,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3801491,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6479681,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4180596,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.407019,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6502431,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.9024476,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.172011,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5657896,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6996346,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7234986,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6894451,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9788606,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.049873,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.090564,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5983011,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.7036671,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9226505,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9443261,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.221102,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4630031,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 212.0171,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 205.3873,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 208.7962,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 217.2057,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 188.7975,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 238.1426,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 216.3577,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 229.756,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 223.6005,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 209.6909,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 220.5449,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 213.5993,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 201.5338,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 452.7015,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 568.8694,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 284.7179,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 504.5993,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "36ae4dbb446703cf3b8e27fdc2d4f940f251ce28",
          "message": "fix typo",
          "timestamp": "2026-02-22T23:19:43-08:00",
          "tree_id": "93a93705fc18417e19bacb8af7a83791aa1c9c58",
          "url": "https://github.com/wwbrannon/arl/commit/36ae4dbb446703cf3b8e27fdc2d4f940f251ce28"
        },
        "date": 1771834003151,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.05471217,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06703509,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2613265,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.379497,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08374616,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2673781,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4941446,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2101411,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.761052,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 17.25853,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04845113,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04970212,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.11841,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.028887,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.643146,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.631858,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.75118,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2045361,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.586877,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.96653,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.235478,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4505682,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8818656,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2761341,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.690837,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1449001,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.587093,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.75194,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.63347,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.39355,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 13.99593,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.7974191,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.331062,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.809898,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.747772,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.58707,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 92.84526,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 129.1584,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.93584,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.20259,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.0897671,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2258451,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6082666,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07615204,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1268111,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1939505,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08689659,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08936162,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1731121,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07893605,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07384806,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07602159,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07162412,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07670757,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.06101909,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 15,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 19.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 31,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 35,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.03506499,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02222206,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02202106,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02239703,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.06716,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07009611,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.0223415,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.04548009,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02627901,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02249208,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.422687,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.69759,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.201981,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.914218,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03137905,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05010358,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 257.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 293.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 225,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 287,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.387852,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4082646,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3906625,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3896196,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3901771,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.417928,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5470075,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5259885,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.083667,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.485773,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5101951,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8826176,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5788021,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.02356,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4320891,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.555228,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6705581,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5113416,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6631896,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9201681,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3865051,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6544031,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4246901,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.415643,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6690201,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.84923,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.117459,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5721191,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7075961,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.721362,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.694046,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.972369,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.04232,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.073057,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.587052,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6884011,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9134896,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.932571,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.205714,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.458899,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 437.9422,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 448.4218,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 436.9754,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 445.9106,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 430.1983,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 461.986,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 508.4508,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 465.4347,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 434.0331,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 445.2283,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 447.4914,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 448.2704,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 439.3483,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 790.4539,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 907.0508,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 753.8627,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1032.55,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "cfe6a583782de7cd132d57a2ffb35469053af5a6",
          "message": "update READMEs",
          "timestamp": "2026-02-23T01:21:37-08:00",
          "tree_id": "bc27b040d34c1e6b759a5f51833897806bf0bb5e",
          "url": "https://github.com/wwbrannon/arl/commit/cfe6a583782de7cd132d57a2ffb35469053af5a6"
        },
        "date": 1771839621159,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04855404,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.05631614,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.1657261,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.229205,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.07737707,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.262787,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4947181,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.1943839,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.708705,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.75213,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04009099,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04090212,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.09163807,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.108438,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.824342,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.549663,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.724184,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.195747,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.566981,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.89906,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2231781,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4338661,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8564855,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2599231,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.605511,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.137718,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.561461,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.5275,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.26792,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.19907,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 13.73613,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.709623,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.196134,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.523868,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.591783,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.05207,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 93.10912,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 125.9339,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.96447,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 30.87915,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08481857,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2041386,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.564414,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.06959512,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1171721,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1782094,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08285604,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.07853907,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1491401,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07571955,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.06825296,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.065259,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.06397202,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07071707,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05522347,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 83.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 68.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 58.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 16,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02117758,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02191798,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03888906,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02663996,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04544907,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07070712,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.01922902,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02447702,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02173311,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.01930905,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.393207,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.647422,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.180375,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.814018,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.02876343,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.04329602,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 255.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 286,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 232.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 296.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.339394,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.3560984,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3437901,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3425235,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3409961,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.3669501,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.4949686,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.4687846,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.038996,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.830181,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.456906,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8448326,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5302075,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 0.9883251,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.380746,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.4972121,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6158016,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.4545876,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.612347,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.870046,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3381765,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6039841,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.3733051,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.3598694,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6206141,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.7901556,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.059683,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5192106,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6640744,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.65805,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6309194,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9102165,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 0.989272,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.030719,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5390206,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6359621,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.8611726,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.8813936,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.127706,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.40342,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 435.5177,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 454.9534,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 435.3409,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 446.8697,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 446.2053,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 474.517,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 517.6127,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 463.5145,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 427.5813,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 463.3272,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 447.9915,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 457.1435,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 463.2363,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 813.3995,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 968.9052,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 769.528,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 991.4501,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "40d83018b44984212c31a1cf479012b739a14509",
          "message": "add DOI",
          "timestamp": "2026-02-23T01:55:08-08:00",
          "tree_id": "b3bfca46ebedc7c25b2277ea32991940098d75e2",
          "url": "https://github.com/wwbrannon/arl/commit/40d83018b44984212c31a1cf479012b739a14509"
        },
        "date": 1771841490738,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.05422207,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06754708,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2607912,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.377177,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08240505,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.261797,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4891995,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2022411,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.671135,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.31281,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04482409,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04602608,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1147261,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.972179,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.572149,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.611101,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.716202,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2060971,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.60159,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.77868,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.23428,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4491236,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8777,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.273644,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.7017,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.145864,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.592242,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.78028,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.57816,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.38801,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.04251,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.797537,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.312049,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.819671,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.75362,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.602965,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 91.59227,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 125.2996,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.5498,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 30.71232,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08990907,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2206651,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.601956,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.06918004,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.123392,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1903481,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08182903,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08778507,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1664881,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08127751,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.06973103,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07408409,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.070262,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07334264,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05911104,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 13.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 21.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02196152,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03300194,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02199656,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02302305,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04331104,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.06865954,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02131006,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02816308,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.04060601,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02259307,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.56967,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.271331,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.312742,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.371763,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.04954805,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05521404,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 245,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 297,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 227,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 270,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.4108821,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.438178,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4149046,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4167836,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4170586,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4417006,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5865421,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5103541,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.051621,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.434941,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.498807,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8652256,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5651015,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.000195,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4178156,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5395391,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6480079,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.4954305,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6466555,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.893775,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3683621,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6330541,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4107371,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4004626,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.647562,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8293886,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.092168,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5583795,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6958476,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.6951466,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.675575,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.948858,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.025407,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.062937,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5836621,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6869555,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.905787,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9257845,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.194975,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4539575,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 426.3201,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 436.9542,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 443.7813,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 439.8306,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 415.0181,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 439.5794,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 476.3743,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 435.4523,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 430.6516,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 453.2866,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 439.7043,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 439.4506,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 433.1404,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 775.8447,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 894.9257,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 732.3913,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 844.2345,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "1a889b8988bea8f4a14b30f223a0edc3d8c84852",
          "message": "don't run coverage on PRs",
          "timestamp": "2026-02-28T12:52:43-08:00",
          "tree_id": "64facff34d1818bdd77b664709392d82802e4ce2",
          "url": "https://github.com/wwbrannon/arl/commit/1a889b8988bea8f4a14b30f223a0edc3d8c84852"
        },
        "date": 1772313031878,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04602608,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06712612,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2580521,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.393825,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.0828451,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2639031,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4895551,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.204923,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.700252,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.48187,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04519505,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04609604,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1153761,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.027152,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.718208,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.662596,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.796999,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.210344,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.632355,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.26565,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2389766,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4566531,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8984581,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2795832,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.754666,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1487881,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.634733,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 11.11023,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.93851,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.70037,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.45767,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8246456,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.347212,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.897103,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.799867,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.871515,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 97.11087,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 131.4144,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.08487,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.64565,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09603408,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2274305,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6267626,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.0785226,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1317621,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1972341,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08701306,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08734857,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1805576,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.0793431,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07825211,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07433898,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07729454,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07585704,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.09012304,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 15,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 24,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.03713463,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02275262,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02214155,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.0367735,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04449312,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.08295011,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.03704906,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.03035204,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02641958,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02231193,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.425318,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.719174,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.219735,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.933897,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03099808,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05046505,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 263,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 316.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 236.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 332.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3869181,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4079671,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3917121,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3915666,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3901796,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4164331,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5492861,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5265235,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.071121,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.519368,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5063811,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8778655,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5830996,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.023793,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4300481,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5539501,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6713441,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5105891,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6679231,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9232245,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3887361,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6580096,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4214866,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4111421,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6772841,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8618576,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.127213,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5818855,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.722072,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7205811,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6943215,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9667606,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.04903,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.081716,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5924971,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6950835,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9160861,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.937812,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.205487,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4601445,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 451.7872,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 460.6287,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 452.8076,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 461.39,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 447.3415,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 477.7504,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 525.3879,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 479.3893,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 446.5419,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 477.9409,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 455.8191,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 461.3668,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 462.2883,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 834.6485,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 984.8214,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 789.2937,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1108.145,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "8c918b564599ce20ad6b598e32884485cc7ada8c",
          "message": "fix link",
          "timestamp": "2026-03-01T00:16:15-08:00",
          "tree_id": "d2ec6e9acf69885f5640d79fe0f45de6eaa98479",
          "url": "https://github.com/wwbrannon/arl/commit/8c918b564599ce20ad6b598e32884485cc7ada8c"
        },
        "date": 1772354000065,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.05671603,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.07680361,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2601871,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.376288,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08253404,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2634971,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4901466,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2046581,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.694417,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.45548,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04547508,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04665705,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1158066,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.044034,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.782007,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.679828,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.79858,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2083791,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.628682,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.39103,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2372031,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4525851,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8905746,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2776691,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.756614,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1476652,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.636401,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.97576,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.97254,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.69959,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.4402,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8155691,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.331975,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.878887,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.787496,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.81792,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 96.27968,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 134.195,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.92621,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.7912,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09012909,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.223859,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6234311,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07468456,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1276241,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1914981,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08587557,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08599111,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1777571,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07788005,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07759006,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07201405,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07668859,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07231504,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.06216613,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 92,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 108,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 86.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.03308203,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03248604,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02258213,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02233707,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.0515416,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.06996107,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02051907,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02628902,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02353406,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02076908,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.405822,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.658088,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.206274,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.862235,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03192952,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05051412,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 263.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 302,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 241.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 302.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3914421,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4113596,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.394378,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3942226,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3958806,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4195796,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.556486,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5358375,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.076354,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.50858,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.525077,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.885251,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.601335,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.022618,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.430606,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5515511,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.669482,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.515961,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6723776,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.933446,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3894636,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6576551,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4217586,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.41174,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6722121,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8570681,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.13093,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5849085,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7180321,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7189991,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.690446,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.972409,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.045221,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.085466,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5930045,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.697064,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9196751,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9383961,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.22113,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4591941,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 455.9841,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 460.9305,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 455.1844,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 460.513,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 455.5406,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 475.6036,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 571.9823,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 452.7525,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 449.4658,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 475.9056,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 457.1944,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 459.2519,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 467.7627,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 894.0412,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 1028.255,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 867.1754,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 896.2746,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "a389798542fb1d6d5f3b04bb2fa4b913671809dd",
          "message": "Reorganize Makefile and improve CRAN submission tooling\n\nRestructure Makefile targets for clarity, switch to devtools::check_built()\nfor more reliable tarball-based checks, and rewrite cran comments script\nto use rcmdcheck::parse_check() and detect initial vs resubmission from\nCRAN. Also adds win-builder and mac-builder check targets, fixes codecov\nbadge URL, and renames CI job for consistency.\n\nCo-Authored-By: Claude Opus 4.6 <noreply@anthropic.com>",
          "timestamp": "2026-03-01T02:18:13-08:00",
          "tree_id": "c8aac508621743c63bdd466af168e1099b962b11",
          "url": "https://github.com/wwbrannon/arl/commit/a389798542fb1d6d5f3b04bb2fa4b913671809dd"
        },
        "date": 1772361995368,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04556612,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06703613,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2613812,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.389995,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08226407,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.263173,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4881751,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2067326,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.720375,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.70372,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04522502,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04612608,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.114825,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.130336,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.770805,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.608633,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.827613,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.20822,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.625606,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.26899,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.237565,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4567162,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.895969,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2826196,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.77977,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.147296,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.6006,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 11.08665,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 16.12282,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.91498,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.5932,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8245651,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.34965,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.873791,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.799438,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.868932,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 96.85746,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 132.8133,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.31375,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 32.55892,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09102002,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2242,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6190101,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07696409,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1281201,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.192611,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08168304,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.09008404,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1730291,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08405757,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07609761,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07174455,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07739058,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07196516,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.08854113,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 26,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 14,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02196658,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02267706,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03786111,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.0252676,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04474359,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07416459,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02027815,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02616009,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02373959,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02018805,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.409106,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.648518,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.193011,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.85045,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03147911,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05085504,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 267.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 306.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 241.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 325.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3971796,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4161901,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3982821,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3975751,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.398722,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4228276,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.552676,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5248885,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.075055,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.429049,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5041901,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.882399,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5795416,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.013334,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.434539,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5591026,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6748396,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5168036,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6694796,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9257796,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3901861,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6571465,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4267299,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4155491,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6757911,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.858599,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.128755,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.584605,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7193381,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7218391,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6961261,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9790471,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.055776,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.096782,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.6001295,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.7057931,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.926877,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.945607,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.222341,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4723706,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 497.9516,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 514.2889,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 514.7867,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 517.8156,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 499.4686,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 540.6576,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 536.1251,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 525.6365,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 521.9828,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 496.7852,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 509.8892,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 515.2768,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 499.2693,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 850.0133,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 998.9866,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 836.8251,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 972.8021,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "51ecc13180420ddf47cdeca921723c7ad9bb1b03",
          "message": "update gitignore",
          "timestamp": "2026-03-01T10:23:22-08:00",
          "tree_id": "b7ac665a195964f5d651865af0fe301707f50e78",
          "url": "https://github.com/wwbrannon/arl/commit/51ecc13180420ddf47cdeca921723c7ad9bb1b03"
        },
        "date": 1772390414681,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04578603,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.0668451,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.259405,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.369767,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08231407,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.262431,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4901316,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.202694,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.679431,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.29353,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04504411,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04630699,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.115616,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.966308,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.563786,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.542806,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.707168,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2066616,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.612512,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.00355,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2366576,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.451569,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.885075,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.275676,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.730878,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1468951,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.617987,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.76988,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.67952,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.5113,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.10761,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8178646,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.336074,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.862069,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.776277,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.789484,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 94.97399,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 129.8684,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.30683,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.66074,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09136106,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.224284,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6166736,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07350207,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1272031,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1912726,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08583057,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.0863871,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1767556,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07730949,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07559708,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07211458,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07181003,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07429905,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.06354903,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 34.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 44,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 36.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 17.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02194114,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02229214,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03285107,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02389005,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04465855,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07131859,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.0254981,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.03048207,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.0265491,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02314406,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.409522,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.731351,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.222702,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.797976,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03128906,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.04998408,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 254.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 294.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 220,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 292.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.382375,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.404757,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.389028,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3870991,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.38764,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4153469,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5430165,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5155799,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.058415,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.481819,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5005661,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8742601,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.566835,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 0.9997051,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4215786,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5428506,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6581061,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5034266,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6583215,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9072275,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3782681,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6483186,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4213186,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.411985,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.666477,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8548495,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.117555,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5787821,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7123316,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7216746,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.695095,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9774771,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.043145,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.078301,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5880646,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6902206,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9044216,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9240551,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.19995,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4587266,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 438.198,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 451.2616,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 440.276,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 452.8446,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 437.4992,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 488.3099,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 483.8037,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 479.4541,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 455.2022,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 443.4133,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 454.2786,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 462.2546,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 446.2502,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 771.3807,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 906.981,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 716.5676,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 988.2585,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "33087ace9b617cc7f3b9398b22ff09abccde0e4e",
          "message": "avoid spurious warnings from url check",
          "timestamp": "2026-03-01T11:26:39-08:00",
          "tree_id": "43d0395c3ee3bd637da2a36f963a869ba9d725b6",
          "url": "https://github.com/wwbrannon/arl/commit/33087ace9b617cc7f3b9398b22ff09abccde0e4e"
        },
        "date": 1772394181215,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04535413,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06748608,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.25705,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.3894,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08241413,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2638826,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4914616,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.202658,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.693543,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.42244,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04498404,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04583597,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.115365,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.00369,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.653416,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.540356,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.736998,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.209872,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.637625,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.05071,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2405192,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4604636,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8984162,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2813751,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.746368,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1486971,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.631012,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.92962,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.76718,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.59051,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.18612,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8188221,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.348936,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.89375,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.794515,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.814093,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 95.71024,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 130.3889,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.94534,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.13092,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09269308,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2338011,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.623588,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07248059,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1282891,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.2007995,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08420757,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.09133108,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.173253,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08457259,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07282104,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07807551,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07322157,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07876207,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.07038662,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 14,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 22,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02231204,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03392802,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02222654,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.03703858,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.0444926,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07238553,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.03318209,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02843852,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02514257,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03431411,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.584095,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.189129,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.371403,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.517722,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03384805,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.08444861,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 251,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 305.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 227,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 294.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.4417971,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.455588,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4748086,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4351981,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4668076,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4598791,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.6196626,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5254815,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.072338,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.515268,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5049025,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8793871,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5829536,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.029383,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4306641,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5563141,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.677627,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5150991,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6656256,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9177221,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3851301,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6579091,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.42302,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.412641,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6674866,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8516556,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.119141,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.578215,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.712135,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7211194,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6935021,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9733416,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.05429,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.095076,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.6008625,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.7044711,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.926551,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9461281,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.218211,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4666021,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 439.2975,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 449.7968,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 443.2379,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 441.5775,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 421.6303,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 443.7752,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 478.5123,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 445.1397,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 436.5983,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 463.8766,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 452.9619,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 450.0578,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 460.1116,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 810.9476,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 810.8518,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 811.5723,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 889.9007,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "dd32bb5bf1185df23274954d4b49f03df962f59c",
          "message": "Merge pull request #5 from wwbrannon/dependabot/github_actions/actions/upload-artifact-7\n\nBump actions/upload-artifact from 6 to 7",
          "timestamp": "2026-03-04T21:32:25-05:00",
          "tree_id": "2896f23f8b09711b9f4e46d33776259d10670626",
          "url": "https://github.com/wwbrannon/arl/commit/dd32bb5bf1185df23274954d4b49f03df962f59c"
        },
        "date": 1772678962840,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.05642604,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.07843657,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2608201,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.383663,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08388702,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.267351,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4940661,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2071481,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.718121,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.81409,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.045605,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04658708,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.115677,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.14332,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.869004,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.766919,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.901621,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2102591,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.636077,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 16.56438,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2377706,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4561856,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8887661,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.275787,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.72902,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1479371,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.623693,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.97895,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 16.00132,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.80074,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.50352,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8214951,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.35201,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.892431,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.796983,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.948809,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 98.32915,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 135.4377,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.81794,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 32.48531,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09036006,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2282427,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6250671,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07122307,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.126968,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1981421,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08123711,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08956355,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1722331,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08182897,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07518614,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07232104,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.0783315,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07272157,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.08579111,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 24.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 31,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 66.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 15,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02343411,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03842154,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02304406,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.03851764,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04547101,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07767102,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02414512,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02883951,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.03784057,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.0359171,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.426986,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.728595,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.221255,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.950576,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03598805,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05845504,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 267,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 308,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 239,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 305.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3889551,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4128191,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3953816,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3930771,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3932621,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4186905,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5513091,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5261761,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.065663,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.605424,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5018811,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8743895,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5767061,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.01053,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4250225,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5480176,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6684731,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5046215,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6595465,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9154816,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.386054,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6537706,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4173876,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4097891,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6622566,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8442675,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.117395,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.569182,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7030386,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7161275,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6900941,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9668526,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.062382,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.112553,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.6060091,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.700857,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9202781,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9435241,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.208335,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4604835,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 447.7492,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 456.3341,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 463.6739,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 471.9835,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 458.7422,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 471.1249,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 499.3282,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 471.8681,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 463.9102,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 458.5051,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 468.5173,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 463.8614,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 465.6625,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 759.8331,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 908.4426,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 781.8001,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1012.092,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "1bfebb5ebe8daa047d72e920f0eb0a3f47ec9cb0",
          "message": "Merge pull request #6 from wwbrannon/v0.1.2\n\nV0.1.2",
          "timestamp": "2026-03-04T23:37:44-05:00",
          "tree_id": "f550e8d51e61bed9b7be01cc264f02c6730588b5",
          "url": "https://github.com/wwbrannon/arl/commit/1bfebb5ebe8daa047d72e920f0eb0a3f47ec9cb0"
        },
        "date": 1772686667982,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04597602,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06759609,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2594686,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.374092,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08367607,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2682101,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.499531,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2064596,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.709577,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.85777,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04524412,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04639709,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.09957608,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.101478,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.803195,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.58668,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.821717,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2079926,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.612787,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.89663,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2392811,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.457944,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8910661,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2819861,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.75692,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1479851,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.621532,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.97192,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.74457,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.67221,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.30013,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8265655,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.360691,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.880358,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.804183,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.875246,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 93.62901,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 132.3539,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.14207,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.68536,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09104505,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2234221,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6136386,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07586705,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.128945,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.192925,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08391659,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08643605,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1771451,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07832609,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07604202,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07171358,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07536559,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07234502,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05535304,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 20,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 13,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02082856,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.020648,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02081902,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02148002,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04081707,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.06328814,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02123904,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02673001,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02395507,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02111011,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.440089,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.78756,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.227042,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.003566,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03353303,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05720207,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 282.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 260,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 255.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 270,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.414408,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4418141,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.42365,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.421075,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.425894,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4480701,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.586579,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5656446,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.171679,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.785116,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5106171,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8809971,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5846901,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.027966,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4337486,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5548741,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6723831,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.510978,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6632761,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9162375,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3890651,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.659625,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.426645,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4163411,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.663857,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8502301,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.113851,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5741401,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7101441,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7216051,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6982221,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9729391,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.054586,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.095242,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.6007595,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.7027401,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.925946,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9490641,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.213582,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4631031,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 585.1662,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 594.8464,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 583.8426,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 594.4702,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 591.5803,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 616.4656,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 637.4874,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 606.7412,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 597.436,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 595.1811,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 592.2374,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 601.3753,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 600.0024,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 903.9834,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 1035.584,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 924.7632,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1066.823,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "e366c7717c4b5fd0e6e70bec4ae865fc49417ef8",
          "message": "Merge pull request #7 from wwbrannon/v0.1.3\n\nV0.1.3",
          "timestamp": "2026-03-12T01:37:33-04:00",
          "tree_id": "f8ae2654269ee8bdce570928d5d97bf2e0a85885",
          "url": "https://github.com/wwbrannon/arl/commit/e366c7717c4b5fd0e6e70bec4ae865fc49417ef8"
        },
        "date": 1773294932934,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04552514,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06697502,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2568186,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.382197,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08250389,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2616481,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.484403,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2026691,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.685679,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.33252,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04498404,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04609604,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1147951,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.011886,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.595483,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.53173,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.670489,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.206034,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.605984,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.94669,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2345825,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4485766,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.880652,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2744571,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.711687,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1456321,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.598385,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.6685,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.54509,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.29097,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 13.92349,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.7916711,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.306341,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.79732,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.749226,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.558056,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 93.25008,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 127.3032,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.80885,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 30.79847,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08773408,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2231611,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6055046,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.070201,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1252085,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1925641,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08023955,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08656154,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1691506,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07990957,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07038098,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07085211,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07392804,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.06992009,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05755213,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 13.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 22.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 15.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02265256,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02134952,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02153008,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.0217756,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04309602,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.06822258,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02266309,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02792198,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02636912,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03580638,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.575753,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.149782,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.384311,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.55748,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03511604,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05983707,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 249,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 291,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 229.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 303.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.4420195,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4545975,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4322405,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4415231,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4304725,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4776156,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5711,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5151551,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.054646,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.442371,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.4949686,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8695916,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5714255,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 0.9968181,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.413892,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5328036,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.646205,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.4947626,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.645899,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.8955246,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3725395,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6335866,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4068591,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.3983171,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.647933,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8258151,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.086836,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.562073,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6937281,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7009915,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6699591,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9488891,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.025117,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.065106,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5881666,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6926171,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.910648,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9208766,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.180836,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4529341,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 441.6434,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 453.0254,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 447.9713,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 449.2888,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 430.3373,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 458.1988,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 464.4188,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 446.8062,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 436.3669,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 461.0028,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 449.1531,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 445.2148,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 456.2683,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 831.7473,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 813.9769,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 820.3569,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 882.8032,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "ed2bb4ba624088f47328d1967d448361962e69d5",
          "message": "Merge pull request #8 from wwbrannon/v0.1.4\n\nV0.1.4",
          "timestamp": "2026-03-13T21:56:46-04:00",
          "tree_id": "b9bef0602f4401ae23e3af0b49d74994ee0d5909",
          "url": "https://github.com/wwbrannon/arl/commit/ed2bb4ba624088f47328d1967d448361962e69d5"
        },
        "date": 1773454439878,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04658697,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06768701,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2603015,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.389416,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08428807,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.266278,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4922102,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2060451,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.707285,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.65647,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04578615,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04689815,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.115937,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.052935,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.711184,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.617772,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.762852,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2069169,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.609191,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.7383,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.2362721,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4526261,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.884233,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.276497,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.737728,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1459486,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.611865,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 11.03135,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 16.0275,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.60363,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.222,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8112426,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.334375,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.892277,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.814101,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.874598,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 96.60478,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 132.8761,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.53417,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 32.00404,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09074406,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2208581,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6156926,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07379858,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.124679,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1874255,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08509413,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08562056,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1706391,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.07840659,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07132906,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07475005,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07135863,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07407402,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05933107,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 22,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 33.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 32.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 31,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02029806,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02030306,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02015813,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02066907,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.03908353,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.0603426,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02017803,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02615905,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02338307,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02053811,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.41723,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.670177,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.225306,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.971455,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03285165,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05105609,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 268,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 295,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 243,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 314.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.3969976,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.416499,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4000376,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3970576,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3981746,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4260721,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5538561,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5325811,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.085405,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.481504,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.515915,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.892534,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.589648,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.032771,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4403986,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5586401,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6835986,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5232086,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6677839,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9229761,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3915076,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.656052,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4206721,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4118656,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6721671,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8508515,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.129387,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5762621,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.7136795,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.717041,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6891941,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9639171,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.056761,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.089552,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5974121,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.7080446,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.92799,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9479181,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.207624,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4643686,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 458.0083,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 457.5361,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 496.7413,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 496.2235,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 440.616,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 514.8032,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 509.7909,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 517.2994,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 459.9146,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 484.7588,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 465.6476,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 463.1983,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 490.5052,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 863.0348,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 1002.271,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 756.1873,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1185.321,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "7aab73e3dd244a2d98038f33fbcffb91146b5b7e",
          "message": "fix workflow",
          "timestamp": "2026-03-23T01:31:14-04:00",
          "tree_id": "baedfdae8ca0754b17d7dbf8c3ad8ba62e171d29",
          "url": "https://github.com/wwbrannon/arl/commit/7aab73e3dd244a2d98038f33fbcffb91146b5b7e"
        },
        "date": 1774244906190,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04600605,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06745616,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2569702,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.403944,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08239399,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2612891,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4843206,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2050441,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.702523,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.61158,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04497403,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.0461461,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.114434,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.038521,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.6914,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.653848,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.757566,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2052641,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.599649,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.90411,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.235239,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4511031,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8814621,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2756406,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.717337,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1462131,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.60607,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.83278,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.66197,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.57341,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.20036,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.7959571,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.314381,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.810631,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.759743,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.713839,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 94.36227,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 130.4908,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 21.93092,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.73752,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.08849608,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2258576,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6158661,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07026159,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1252091,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.193396,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08107658,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08650706,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1695926,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08096657,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07159356,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07117307,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07533602,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07099804,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.06515207,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 24.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 14.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 55.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02207659,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02239703,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.03756059,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02267305,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.05205203,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.07024105,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02271205,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02892409,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.03931858,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03738509,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.414899,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 3.704429,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.217416,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 5.92053,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03116811,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.04976301,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 271.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 306,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 230,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 311.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.385396,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4056831,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3887016,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3907306,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3883361,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4202006,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5463071,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5218866,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.075351,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.549829,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5000351,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8778715,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5650716,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.005806,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4237326,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5431051,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.659928,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5031711,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6555105,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9040956,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3797851,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.642576,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4158776,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.406259,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.6571086,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8381316,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.102015,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.563884,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6987166,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7083691,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6837581,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.959984,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.023914,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.067872,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5859151,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6894836,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9147946,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9295621,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.198115,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4597389,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 448.5207,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 452.0459,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 448.2364,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 454.7703,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 444.6527,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 470.431,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 518.3531,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 473.4479,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 438.4131,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 470.6464,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 453.254,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 453.394,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 453.7453,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 828.2968,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 982.8416,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 719.5325,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1084.707,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "distinct": true,
          "id": "5694bceff305cd81463a8b6312f9c77279a67fcc",
          "message": "update badges",
          "timestamp": "2026-03-23T02:08:15-04:00",
          "tree_id": "724cf8233e8962148a5b4202923f518f3c6f8555",
          "url": "https://github.com/wwbrannon/arl/commit/5694bceff305cd81463a8b6312f9c77279a67fcc"
        },
        "date": 1774247269491,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04687812,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06810715,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2605261,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.396226,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.08327304,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2617231,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.486157,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2050581,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.691048,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.53461,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.04509406,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04615611,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.1147521,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 5.03274,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.683766,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.638363,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.735332,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2068931,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.60712,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.85098,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.23578,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.45261,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.884091,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2776191,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.744124,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1462621,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.612185,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 11.20455,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.60934,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.39268,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.19624,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.8337491,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.356904,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.94174,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.818201,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 9.789113,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 113.1429,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 153.1727,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 24.79736,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 36.43926,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09337958,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2347821,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6851876,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07810554,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1363491,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.2030686,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.09065412,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08860556,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.18482,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.08034997,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.08002907,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07379206,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07622706,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07526012,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.07048162,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 31.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 42.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 39.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 76.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.044393,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.02440508,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02690009,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.02412545,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.05144108,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.06338907,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02195162,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02706563,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02482109,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02082915,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.664539,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.366892,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.317126,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.73123,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.03270112,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05233253,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 314.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 333,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 288,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 353.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.4025656,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4257691,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4082815,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4047295,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4018601,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4331581,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.5720176,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5460635,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.081964,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.868323,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5339811,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8771971,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5807186,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.02672,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.430568,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5518096,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6758805,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5214276,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6783955,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9667285,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.4091036,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.7424751,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4851451,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4652276,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.8196246,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 1.051697,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.320037,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.6743781,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.834652,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.8219241,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.7831911,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 1.117793,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.217314,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.158675,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.6338126,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.763459,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 1.056807,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 1.064962,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.345944,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4661066,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 494.5294,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 513.7639,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 539.4583,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 547.0575,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 446.1173,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 581.0217,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 680.3122,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 523.4967,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 490.8114,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 541.2479,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 547.6565,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 551.7188,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 497.1135,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 938.8109,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 1045.134,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 1093.513,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 1217.417,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "b6381ffe003a3c49fe551924ad287420f2b84009",
          "message": "Merge pull request #9 from wwbrannon/dependabot/github_actions/codecov/codecov-action-6.0.0\n\nBump codecov/codecov-action from 5.5.2 to 6.0.0",
          "timestamp": "2026-04-24T20:31:47-04:00",
          "tree_id": "edac8a3962df9655649bfd6566c59c0fce64cc05",
          "url": "https://github.com/wwbrannon/arl/commit/b6381ffe003a3c49fe551924ad287420f2b84009"
        },
        "date": 1777078212291,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.04592515,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.06713497,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.2603626,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.395315,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.083255,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.260307,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.4799771,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.2045481,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.704698,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 16.54908,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.05225802,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.04608708,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.114394,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.995302,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 7.637127,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 4.519783,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 5.711632,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.2054396,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.593135,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 15.6235,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.234088,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.4543401,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.8856066,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2729401,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.696552,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1447711,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.597553,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 10.87656,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 15.73215,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 12.4815,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 14.15242,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.800862,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.315095,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.820603,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.762971,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.69895,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 96.52057,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 130.9704,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 22.48896,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 31.60221,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.09596953,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.2348146,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.6374171,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.07553102,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.1259454,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1913131,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.08583098,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.08660706,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.172503,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.0788421,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.07474457,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.07256557,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.07032102,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.07570104,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.05829352,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 13,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 21.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 16.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 13,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.02154056,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03526115,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.02292299,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.03603211,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.04372292,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.06934453,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.02206658,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02814317,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.02677058,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.03363308,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.598515,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 4.102071,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.332452,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 6.493202,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.05531858,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.05543907,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 256,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 301.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 227,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 289,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.420291,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.4578556,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.4316121,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.4292371,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.4399221,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.4479976,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.590915,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.5224371,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 1.052949,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 6.338455,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.5032211,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.8651475,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.5737381,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 1.008941,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.4259461,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.5473685,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.6647981,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.5067424,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.6561566,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.9057331,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.3848041,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.6522795,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.4206865,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.4117651,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.659037,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.8390236,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.092778,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5667191,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.6942685,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.7080085,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6837981,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.9581615,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 1.039248,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 1.089537,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.6013496,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.703405,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.9124511,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.9389156,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.200544,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.4580611,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 444.2988,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 454.2839,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 452.3327,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 451.4254,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 445.1131,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 446.6193,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 492.2167,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 453.2796,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 443.9682,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 477.4947,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 457.4995,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 458.407,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 452.924,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 828.648,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 883.2335,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 766.3756,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 894.7901,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "54eed11702be7b826b44bfd724e82c4edb42d348",
          "message": "Merge pull request #19 from wwbrannon/fix-install-upgrade\n\nFix make install with current devtools",
          "timestamp": "2026-12-27T18:41:49-06:00",
          "tree_id": "880ffae2c6f694c8c435e51ba2ab8e398e9ffa04",
          "url": "https://github.com/wwbrannon/arl/commit/54eed11702be7b826b44bfd724e82c4edb42d348"
        },
        "date": 1798419280994,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.02433604,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.03333902,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.09229605,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 0.7431056,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.045578,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.1547991,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.2922411,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.1080291,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 0.945806,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 9.38936,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.02462661,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.02513255,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.05250808,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 2.876187,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 4.343814,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 2.697458,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 3.39291,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.1213891,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 0.9674191,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 10.12842,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.1361211,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.2576401,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.5246251,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.1597661,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 1.60511,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.08229213,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 0.9224621,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 6.538023,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 9.280141,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 7.420866,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 8.488652,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.4205255,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 0.7074036,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 1.501676,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 0.9835365,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 4.96112,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 59.16356,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 73.94499,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 13.12755,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 19.08411,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.04887261,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.118445,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.3387716,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.03954355,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.07363409,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.1062571,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.04760013,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.04548795,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.08862163,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.04416506,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.03940309,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.03927806,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.04020962,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.03911811,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.03461161,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 60,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 53,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 62,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 8.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.01233851,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.01273904,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.01286913,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.01254299,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.02605846,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.03814203,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.01270394,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.01547759,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.01438102,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.01446664,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 0.958538,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 2.460026,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 0.7878904,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 3.803038,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.02014008,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.04005962,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 191,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 186.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 184,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 187,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.2430346,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.2573201,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.2358741,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.23343,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.2299501,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.2584725,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.3485956,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.656285,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 0.7142511,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 4.753737,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.3054315,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.5892155,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.4481776,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 0.6739411,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.2199601,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.2842401,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.3535526,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.262248,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.3556456,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.5086216,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.193025,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.33822,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.2103711,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.2075771,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.3445691,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.4474316,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 0.5936374,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.2914011,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.3674181,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.398554,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.3802321,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.5309046,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 0.5791861,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 0.6084996,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.3141251,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.369942,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.5096586,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.5126082,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 0.6571516,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.2437455,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 327.62,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 305.038,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 338.724,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 375.7471,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 371.0301,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 382.8219,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 451.1479,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 327.513,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 327.0008,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 314.1596,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 343.3565,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 344.5707,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 357.7709,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 631.7172,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 767.3162,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 688.2015,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 666.0814,
            "unit": "ms"
          }
        ]
      },
      {
        "commit": {
          "author": {
            "email": "will.brannon@gmail.com",
            "name": "William Brannon",
            "username": "wwbrannon"
          },
          "committer": {
            "email": "noreply@github.com",
            "name": "GitHub",
            "username": "web-flow"
          },
          "distinct": true,
          "id": "ba8b94486111d494a95ff32ca2256d0228f3923e",
          "message": "Merge pull request #16 from wwbrannon/dependabot/github_actions/codecov/codecov-action-7.0.0\n\nBump codecov/codecov-action from 6.0.0 to 7.0.0",
          "timestamp": "2026-12-27T23:27:42-06:00",
          "tree_id": "844adb3074ace8851937099ac3b66c18c71fa623",
          "url": "https://github.com/wwbrannon/arl/commit/ba8b94486111d494a95ff32ca2256d0228f3923e"
        },
        "date": 1798436590915,
        "tool": "customSmallerIsBetter",
        "benches": [
          {
            "name": "tokenizer/strings/10 chars",
            "value": 0.03721245,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/100 chars",
            "value": 0.04790002,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/1K chars",
            "value": 0.1573191,
            "unit": "ms"
          },
          {
            "name": "tokenizer/strings/10K chars",
            "value": 1.505881,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/10 levels",
            "value": 0.06149104,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/50 levels",
            "value": 0.2060925,
            "unit": "ms"
          },
          {
            "name": "tokenizer/nested/100 levels",
            "value": 0.3999075,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Small (3 exprs)",
            "value": 0.1525739,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Medium (30 exprs)",
            "value": 1.354755,
            "unit": "ms"
          },
          {
            "name": "tokenizer/mixed/Large (300 exprs)",
            "value": 13.82289,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/No escapes",
            "value": 0.03111351,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Few escapes",
            "value": 0.03124203,
            "unit": "ms"
          },
          {
            "name": "tokenizer/escapes/Many escapes",
            "value": 0.07442595,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/fibonacci.arl",
            "value": 4.01815,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/quicksort.arl",
            "value": 5.997578,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/graph-paths.arl",
            "value": 3.709188,
            "unit": "ms"
          },
          {
            "name": "tokenizer/real/macro-examples.arl",
            "value": 4.568772,
            "unit": "ms"
          },
          {
            "name": "parser/flat/10 elements",
            "value": 0.1586321,
            "unit": "ms"
          },
          {
            "name": "parser/flat/100 elements",
            "value": 1.309378,
            "unit": "ms"
          },
          {
            "name": "parser/flat/1000 elements",
            "value": 12.93205,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 5",
            "value": 0.1833461,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 10",
            "value": 0.3528281,
            "unit": "ms"
          },
          {
            "name": "parser/nested/Depth 20",
            "value": 0.7162921,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/Single quote expr",
            "value": 0.2131464,
            "unit": "ms"
          },
          {
            "name": "parser/sugar/10 quote exprs",
            "value": 2.154545,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/Few NULLs",
            "value": 0.1096646,
            "unit": "ms"
          },
          {
            "name": "parser/nulls/100 NULLs",
            "value": 1.270294,
            "unit": "ms"
          },
          {
            "name": "parser/real/fibonacci.arl",
            "value": 8.456828,
            "unit": "ms"
          },
          {
            "name": "parser/real/quicksort.arl",
            "value": 12.49394,
            "unit": "ms"
          },
          {
            "name": "parser/real/graph-paths.arl",
            "value": 9.727467,
            "unit": "ms"
          },
          {
            "name": "parser/real/macro-examples.arl",
            "value": 11.26808,
            "unit": "ms"
          },
          {
            "name": "macro/simple/Simple macro",
            "value": 0.6939011,
            "unit": "ms"
          },
          {
            "name": "macro/complex/Complex macro",
            "value": 1.157399,
            "unit": "ms"
          },
          {
            "name": "macro/nested/Nested macros",
            "value": 2.43848,
            "unit": "ms"
          },
          {
            "name": "macro/hygiene/With hygiene",
            "value": 1.653088,
            "unit": "ms"
          },
          {
            "name": "macro/heavy/Macro-heavy",
            "value": 8.010869,
            "unit": "ms"
          },
          {
            "name": "macro/real/fibonacci.arl",
            "value": 82.81697,
            "unit": "ms"
          },
          {
            "name": "macro/real/quicksort.arl",
            "value": 115.3471,
            "unit": "ms"
          },
          {
            "name": "macro/real/graph-paths.arl",
            "value": 17.88225,
            "unit": "ms"
          },
          {
            "name": "macro/real/macro-examples.arl",
            "value": 26.26922,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Single add",
            "value": 0.06975105,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Nested adds",
            "value": 0.1761176,
            "unit": "ms"
          },
          {
            "name": "compile/arithmetic/Many adds",
            "value": 0.492431,
            "unit": "ms"
          },
          {
            "name": "compile/calls/1 arg",
            "value": 0.0546251,
            "unit": "ms"
          },
          {
            "name": "compile/calls/5 args",
            "value": 0.09715353,
            "unit": "ms"
          },
          {
            "name": "compile/calls/10 args",
            "value": 0.150685,
            "unit": "ms"
          },
          {
            "name": "compile/special/if",
            "value": 0.06612943,
            "unit": "ms"
          },
          {
            "name": "compile/special/define",
            "value": 0.06489648,
            "unit": "ms"
          },
          {
            "name": "compile/special/lambda",
            "value": 0.1243525,
            "unit": "ms"
          },
          {
            "name": "compile/special/begin",
            "value": 0.06182498,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(10)",
            "value": 0.05472754,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/fibonacci(12)",
            "value": 0.05495211,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(100)",
            "value": 0.05329889,
            "unit": "ms"
          },
          {
            "name": "compile/recursive/factorial(500)",
            "value": 0.05516654,
            "unit": "ms"
          },
          {
            "name": "compile/closures/Create closure",
            "value": 0.04455098,
            "unit": "ms"
          },
          {
            "name": "compile/real/fibonacci.arl",
            "value": 24,
            "unit": "ms"
          },
          {
            "name": "compile/real/quicksort.arl",
            "value": 30.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/graph-paths.arl",
            "value": 38.5,
            "unit": "ms"
          },
          {
            "name": "compile/real/macro-examples.arl",
            "value": 20.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Single add",
            "value": 0.01686206,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Nested adds",
            "value": 0.03435102,
            "unit": "ms"
          },
          {
            "name": "r-eval/arithmetic/Many adds",
            "value": 0.01835404,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/1 arg",
            "value": 0.01746358,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/5 args",
            "value": 0.02998696,
            "unit": "ms"
          },
          {
            "name": "r-eval/calls/10 args",
            "value": 0.04671054,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/if",
            "value": 0.01619651,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/define",
            "value": 0.02050202,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/lambda",
            "value": 0.018347,
            "unit": "ms"
          },
          {
            "name": "r-eval/special/begin",
            "value": 0.02918753,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(10)",
            "value": 1.169499,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/fibonacci(12)",
            "value": 2.980272,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(100)",
            "value": 1.043385,
            "unit": "ms"
          },
          {
            "name": "r-eval/recursive/factorial(500)",
            "value": 4.816113,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Create closure",
            "value": 0.02305506,
            "unit": "ms"
          },
          {
            "name": "r-eval/closures/Call closure",
            "value": 0.03541796,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/fibonacci.arl",
            "value": 218.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/quicksort.arl",
            "value": 241.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/graph-paths.arl",
            "value": 188.5,
            "unit": "ms"
          },
          {
            "name": "r-eval/real/macro-examples.arl",
            "value": 244.5,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/car (10)",
            "value": 0.2985265,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/cdr (10)",
            "value": 0.3260075,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (10)",
            "value": 0.3042425,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (100)",
            "value": 0.3103396,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/length (1000)",
            "value": 0.3067685,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (10)",
            "value": 0.3359365,
            "unit": "ms"
          },
          {
            "name": "stdlib/list_ops/reverse (100)",
            "value": 0.4616295,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (10)",
            "value": 0.4404584,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (100)",
            "value": 0.9305305,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/map (1000)",
            "value": 5.124961,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (10)",
            "value": 0.4112301,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/filter (100)",
            "value": 0.7595021,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (10)",
            "value": 0.490936,
            "unit": "ms"
          },
          {
            "name": "stdlib/higher_order/reduce (100)",
            "value": 0.8753936,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Single function",
            "value": 0.3477305,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Two composed",
            "value": 0.461891,
            "unit": "ms"
          },
          {
            "name": "stdlib/compose/Three composed",
            "value": 0.5731756,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (2 args)",
            "value": 0.4356131,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (5 args)",
            "value": 0.5831351,
            "unit": "ms"
          },
          {
            "name": "stdlib/strings/string-concat (10 args)",
            "value": 0.8204491,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/null?",
            "value": 0.2979801,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/list?",
            "value": 0.558965,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/number?",
            "value": 0.336718,
            "unit": "ms"
          },
          {
            "name": "stdlib/predicates/string?",
            "value": 0.328545,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/cons (single)",
            "value": 0.5718571,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (2 lists)",
            "value": 0.740596,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/append (large)",
            "value": 1.030309,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (10)",
            "value": 0.5119295,
            "unit": "ms"
          },
          {
            "name": "stdlib/construction/range (100)",
            "value": 0.637895,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map then filter",
            "value": 0.6155715,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/filter then map",
            "value": 0.6077556,
            "unit": "ms"
          },
          {
            "name": "stdlib/nested/map, filter, reduce",
            "value": 0.8737809,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean positional",
            "value": 0.9090091,
            "unit": "ms"
          },
          {
            "name": "interop/calls/mean named",
            "value": 0.9633174,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq positional",
            "value": 0.5069431,
            "unit": "ms"
          },
          {
            "name": "interop/calls/seq named",
            "value": 0.6143105,
            "unit": "ms"
          },
          {
            "name": "interop/objects/vector",
            "value": 0.7965936,
            "unit": "ms"
          },
          {
            "name": "interop/objects/list",
            "value": 0.812509,
            "unit": "ms"
          },
          {
            "name": "interop/objects/data.frame",
            "value": 1.133105,
            "unit": "ms"
          },
          {
            "name": "interop/objects/formula",
            "value": 0.377749,
            "unit": "ms"
          },
          {
            "name": "modules/import/import binding",
            "value": 439.8334,
            "unit": "ms"
          },
          {
            "name": "modules/import/import control",
            "value": 420.5793,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/load",
            "value": 412.0699,
            "unit": "ms"
          },
          {
            "name": "modules/load_run/run",
            "value": 408.5638,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Micro",
            "value": 401.6377,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Small",
            "value": 409.7285,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Medium",
            "value": 507.9635,
            "unit": "ms"
          },
          {
            "name": "e2e/synthetic/Deep recursion",
            "value": 409.7226,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/1K string",
            "value": 403.4592,
            "unit": "ms"
          },
          {
            "name": "e2e/strings/10K string",
            "value": 408.747,
            "unit": "ms"
          },
          {
            "name": "e2e/args/50 args",
            "value": 401.8814,
            "unit": "ms"
          },
          {
            "name": "e2e/args/100 args",
            "value": 403.0115,
            "unit": "ms"
          },
          {
            "name": "e2e/repl/REPL session",
            "value": 388.0764,
            "unit": "ms"
          },
          {
            "name": "e2e/real/fibonacci.arl",
            "value": 743.9097,
            "unit": "ms"
          },
          {
            "name": "e2e/real/quicksort.arl",
            "value": 816.6875,
            "unit": "ms"
          },
          {
            "name": "e2e/real/graph-paths.arl",
            "value": 711.0706,
            "unit": "ms"
          },
          {
            "name": "e2e/real/macro-examples.arl",
            "value": 834.56,
            "unit": "ms"
          }
        ]
      }
    ]
  }
}