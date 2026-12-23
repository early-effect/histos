| fixture | tool | task | median-ms | first-ms | rebuilt |
| --- | --- | --- | ---: | ---: | --- |
| graph | histos-jar | cold-compile | 1397 | 3686 | core,idle,service,web,app | idle,core,service,app,web | idle,core,service,app,web |
| graph | histos-jar | noop-compile | 485 | 485 |  |  |  |
| graph | histos-jar | comment-compile | 547 | 552 | core | core | core |
| graph | histos-jar | signature-compile | 693 | 693 | core,service,web,app | core,service,web,app | core,service,web,app |
| graph | histos-jar | resolve | 799 | 939 |  |  |  |
| graph | histos-client | cold-compile | 878 | 1396 | idle,core,service,web,app | core,idle,service,app,web | idle,core,service,app,web |
| graph | histos-client | noop-compile | 19 | 26 |  |  |  |
| graph | histos-client | comment-compile | 89 | 102 | core | core | core |
| graph | histos-client | signature-compile | 177 | 197 | core,service,web,app | core,service,web,app | core,service,web,app |
| graph | sbt-zipx | cold-compile | 381 | 7064 | idle,core,coreJS,service,web,app | idle,core,coreJS,service,web,app | idle,coreJS,core,service,web,app |
| graph | sbt-zipx | noop-compile | 108 | 108 |  |  |  |
| graph | sbt-zipx | comment-compile | 138 | 136 | core,coreJS | core,coreJS | core,coreJS |
| graph | sbt-zipx | signature-compile | 138 | 178 | core,coreJS | core,coreJS | core,coreJS |
| graph | sbt | cold-compile | 408 | 5887 | coreJs,core,idle,service,web,app | idle,core,coreJs,service,web,app | core,coreJs,idle,service,web,app |
| graph | sbt | noop-compile | 104 | 117 |  |  |  |
| graph | sbt | comment-compile | 128 | 150 | core,coreJs | core,coreJs | core,coreJs |
| graph | sbt | signature-compile | 150 | 157 | core,coreJs | core,coreJs | core,coreJs |
| lib-zio | histos-jar | cold-compile | 1344 | 3512 | lib | lib | lib |
| lib-zio | histos-jar | noop-compile | 481 | 481 |  |  |  |
| lib-zio | histos-jar | comment-compile | 663 | 678 | lib | lib | lib |
| lib-zio | histos-jar | signature-compile | 610 | 610 | lib | lib | lib |
| lib-zio | histos-jar | test | 553 | 2395 |  |  |  |
| lib-zio | histos-jar | test-quick | 494 | 488 |  |  |  |
| lib-zio | histos-jar | publish-local | 705 | 830 |  |  |  |
| lib-zio | histos-jar | resolve | 706 | 934 |  |  |  |
| lib-zio | histos-client | cold-compile | 870 | 1341 | lib | lib | lib |
| lib-zio | histos-client | noop-compile | 14 | 20 |  |  |  |
| lib-zio | histos-client | comment-compile | 198 | 234 | lib | lib | lib |
| lib-zio | histos-client | signature-compile | 142 | 177 | lib | lib | lib |
| lib-zio | histos-client | test | 95 | 1922 |  |  |  |
| lib-zio | histos-client | test-quick | 23 | 23 |  |  |  |
| lib-zio | sbt-zipx | cold-compile | 331 | 5236 | lib | lib | lib |
| lib-zio | sbt-zipx | noop-compile | 79 | 79 |  |  |  |
| lib-zio | sbt-zipx | comment-compile | 208 | 222 | lib | lib | lib |
| lib-zio | sbt-zipx | signature-compile | 166 | 171 | lib | lib | lib |
| lib-zio | sbt-zipx | test | 237 | 553 | lib |  |  |
| lib-zio | sbt-zipx | test-quick | 84 | 91 |  |  |  |
| lib-zio | sbt-zipx | publish-local | 191 | 513 |  |  |  |
| lib-zio | sbt | cold-compile | 330 | 4535 | lib | lib | lib |
| lib-zio | sbt | noop-compile | 77 | 77 |  |  |  |
| lib-zio | sbt | comment-compile | 213 | 213 | lib | lib | lib |
| lib-zio | sbt | signature-compile | 163 | 168 | lib | lib | lib |
| lib-zio | sbt | test | 200 | 559 | lib |  |  |
| lib-zio | sbt | test-quick | 80 | 86 |  |  |  |
| lib-zio | sbt | publish-local | 196 | 476 |  |  |  |
| plugin-lab | histos-jar | cold-compile | 1791 | 7663 | app,echo,plugin | echo,app,plugin | echo,app,plugin |
| plugin-lab | histos-jar | noop-compile | 491 | 494 |  |  |  |
| plugin-lab | histos-jar | comment-compile | 531 | 620 | echo | echo | echo |
| plugin-lab | histos-jar | plugin-source-compile | 771 | 872 | plugin | plugin | plugin |
| plugin-lab | histos-jar | plugin-load-cold | 460 | 460 |  |  |  |
| plugin-lab | histos-jar | plugin-load-warm | 458 | 458 |  |  |  |
| plugin-lab | histos-jar | plugin-task | 473 | 508 |  |  |  |
| plugin-lab | histos-client | cold-compile | 1283 | 1807 | app,echo,plugin | app,echo,plugin | app,echo,plugin |
| plugin-lab | histos-client | noop-compile | 37 | 47 |  |  |  |
| plugin-lab | histos-client | comment-compile | 79 | 161 | echo | echo | echo |
| plugin-lab | histos-client | plugin-source-compile | 320 | 365 | plugin | plugin | plugin |
| plugin-lab | histos-client | plugin-task | 23 | 54 |  |  |  |
| plugin-lab | sbt-zipx | cold-compile | 246 | 5231 | echo,app | echo,app | app,echo |
| plugin-lab | sbt-zipx | noop-compile | 77 | 80 |  |  |  |
| plugin-lab | sbt-zipx | comment-compile | 121 | 128 | echo | echo | echo |
| plugin-lab | sbt | cold-compile | 251 | 4593 | echo,app | app,echo | app,echo |
| plugin-lab | sbt | noop-compile | 75 | 77 |  |  |  |
| plugin-lab | sbt | comment-compile | 122 | 122 | echo | echo | echo |

Process start is included. histos-jar and histos-client are separate gates. sbt rows run with --sbt. Cold reports the first sample because sbt 2 keeps a disk cache across clean. Wall clock does not fail CI.