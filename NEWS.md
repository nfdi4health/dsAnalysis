## [1.1.0](https://github.com/nfdi4health/dsAnalysis/compare/1.0.0...1.1.0) (2026-12-02)

### Features

* new analysis projects call datashield-workflows@v1 ([a5c803a](https://github.com/nfdi4health/dsAnalysis/commit/a5c803ae7cc8fb3babb4ac4c4646bcb9ace7ee7f))
* subscription-logins in the analysis caller template ([70eaf4f](https://github.com/nfdi4health/dsAnalysis/commit/70eaf4fd2c30790d2c75e0543ad70cdff0fbe31f))

## 1.0.0 (2026-12-02)

### ⚠ BREAKING CHANGES

* initMockdata() is now initMockData().
* initProject() without a path now stops with an error
  instead of creating the project in the home directory; pass
  path = "~" (or "home") to keep the old behaviour.

### Features

* add analysis plan template to initProject() ([d4672fc](https://github.com/nfdi4health/dsAnalysis/commit/d4672fcccc8738b9383efc4af4dc4b7108c0e04c))
* add bot-suggest blocks to main.R and dependencies.R templates ([4146753](https://github.com/nfdi4health/dsAnalysis/commit/414675312536c6da4e7ff585c1dd298fcb051200))
* add datashield-analysis-suggest workflow to initProject() ([9cbe2c7](https://github.com/nfdi4health/dsAnalysis/commit/9cbe2c7b82eb6ef6886d758f0b53cfe5cce24a73))
* add list_dsPackages() to browse the DataSHIELD package catalogue ([e5c1efa](https://github.com/nfdi4health/dsAnalysis/commit/e5c1efacfbca1fe0cb9fc142c467eb5e105438a0))
* add package citation script to the project template ([7da2d30](https://github.com/nfdi4health/dsAnalysis/commit/7da2d305d5a3c28394da257b72b7184143c68f73))
* add remove_dsPackage() ([f1bc080](https://github.com/nfdi4health/dsAnalysis/commit/f1bc0807f35be67a8d93e47724bc0c9f4d07cb6f))
* add sync_dsPackages() to match the local setup to the servers ([b8d63b0](https://github.com/nfdi4health/dsAnalysis/commit/b8d63b06850893d28b68ebf40277e659bdd78a71))
* add_dsPackage() records packages in dependencies.R ([b72b811](https://github.com/nfdi4health/dsAnalysis/commit/b72b8110d13c31bab011d2d29544564f5b282564))
* adding DSLite feature in setup ([e1eeb67](https://github.com/nfdi4health/dsAnalysis/commit/e1eeb6712997750d012042dc857368f5bc90d097))
* basic new function to add dsPackages to the DSLite Setup, [#4](https://github.com/nfdi4health/dsAnalysis/issues/4) ([cbe4fb8](https://github.com/nfdi4health/dsAnalysis/commit/cbe4fb8e14e28093d64d0f546e2e67a81d251554))
* Claude subscription as an option for the analysis workflow ([bf57d07](https://github.com/nfdi4health/dsAnalysis/commit/bf57d073d51a69f8bc649f0dbdb2b704d12a9715))
* find install sources and versions in the DataSHIELD catalogue ([081aa39](https://github.com/nfdi4health/dsAnalysis/commit/081aa396298ec174bcf17587c9575b6ae26dc07a))
* initPlanPackages() writes the plan's studies and packages from the servers ([126cd26](https://github.com/nfdi4health/dsAnalysis/commit/126cd260cbcff794af36aa8851c98916911791aa))
* initProject() adds the clean-up of the bots' branches ([0849e22](https://github.com/nfdi4health/dsAnalysis/commit/0849e221cb5d791b99e5735a69f8601c19601b77))
* initProject() asks before using the home directory ([d138ba9](https://github.com/nfdi4health/dsAnalysis/commit/d138ba9b26f7f661c84c1e0307fd1610c0a45822))
* initProject() needs the folder to create the project in ([28b931b](https://github.com/nfdi4health/dsAnalysis/commit/28b931b4761aa74f1a8c823f812b8c825006778f))
* initVariables() writes config/variables.yml from the servers ([d31e314](https://github.com/nfdi4health/dsAnalysis/commit/d31e3144c335873f20fdaf69e0b114b71b05c9a8))
* initVariables() writes the pooled 25% and 75% quantiles as range ([fd672d6](https://github.com/nfdi4health/dsAnalysis/commit/fd672d6835524b8426a35ce9e6f3d5c5f87119ed))
* install_dsPackage() and check_project() handle renv for analysts ([ff69de7](https://github.com/nfdi4health/dsAnalysis/commit/ff69de7bf0614fc608c9e70483ac6bee073b857b))
* mock data initiation from connected DataSHIELD sources integrated in a basic version; closes [#2](https://github.com/nfdi4health/dsAnalysis/issues/2) ([b38568a](https://github.com/nfdi4health/dsAnalysis/commit/b38568ab7d00865a94f038ab053f1150d20c91a9))
* name the plan and variables paths in the project's bot workflow ([7b0ae31](https://github.com/nfdi4health/dsAnalysis/commit/7b0ae31f08c37bbebac4f9fb7bc9ea88d7b3380b))
* plan template declares the server packages once; the bot reruns on a ticked package box ([331d6ab](https://github.com/nfdi4health/dsAnalysis/commit/331d6abba2fd1673051ed0db3e27b15984ed50cb))
* restore 99_DSLiteLearning.R in the project template ([ecba451](https://github.com/nfdi4health/dsAnalysis/commit/ecba451028df84cb61f05ac92a6d4b53800e59b4))
* run the analysis workflow when config/variables.yml changes ([546fdfb](https://github.com/nfdi4health/dsAnalysis/commit/546fdfb2fc39c72f416095df8acd9f21c9ea6bf1))
* update mockdata work has started, simplifications on dslite setup ([2ed3d48](https://github.com/nfdi4health/dsAnalysis/commit/2ed3d4848194518f5b4a4f565d567098885309e2))
* updating initMockData function ([55f01c8](https://github.com/nfdi4health/dsAnalysis/commit/55f01c8d09519acfe32ceeaba784c71d8d22a8c3))
* updating initProject functionality with regards to pathing and naming ([3b328e6](https://github.com/nfdi4health/dsAnalysis/commit/3b328e64bb0e124b25fbc1fcf210a422002bed96))
* working on mock data function ([1a7baa8](https://github.com/nfdi4health/dsAnalysis/commit/1a7baa88b2c767c7bc505f6ff3f6c0ee8838458f))

### Bug Fixes

* added fs to dependencies ([4918640](https://github.com/nfdi4health/dsAnalysis/commit/49186407980721c3b46619f6b3f8712f5974f7df))
* adding dsAnalysis to dependencies file for renv ([012ec50](https://github.com/nfdi4health/dsAnalysis/commit/012ec50e734f5cbc4852383af65ac5607609244e))
* addressing changes in dsSupportClient ([da4108e](https://github.com/nfdi4health/dsAnalysis/commit/da4108e46dc3016a8343720bdc988760792c6c59))
* import declarations ([d95993e](https://github.com/nfdi4health/dsAnalysis/commit/d95993ebd822a667c734dbd0bee7edbdf621d84b))
* initMockdata() uses the given connections throughout ([9b7a42a](https://github.com/nfdi4health/dsAnalysis/commit/9b7a42ae0c4e4a15903dad004e52dfedf7be19fb))
* initProject() installs into the project library, not the caller's ([d69c81c](https://github.com/nfdi4health/dsAnalysis/commit/d69c81c97f4082d3440505e6fa5ebb5f7af034fe))
* initVariables() leaves out studies where a variable is all missing ([7518f21](https://github.com/nfdi4health/dsAnalysis/commit/7518f21c0bde0783732dfd12d091b5fce5193c67))
* keep ds.quantileMean()'s message out of initVariables() ([df93397](https://github.com/nfdi4health/dsAnalysis/commit/df933979c2bff7c4dd888e138022b41dc6056f6e))
* keep resourcer out of the plan and the DSLite setup ([cc973bd](https://github.com/nfdi4health/dsAnalysis/commit/cc973bdf03890a7e78475c6468922ea69ad944c8))
* list_dsPackages() copes with packages the catalogue couldn't read ([ee4a568](https://github.com/nfdi4health/dsAnalysis/commit/ee4a568e674f6425bb742d5171de86118183bbad))
* make add_dsPackage() a no-op when all packages are present ([984e7d2](https://github.com/nfdi4health/dsAnalysis/commit/984e7d2f943d30b4758734d536ccdddbb27f54a9))
* mini fix to package declaration ([b6428d8](https://github.com/nfdi4health/dsAnalysis/commit/b6428d8517e1aeab2510663964d1bfc6e2cc0356))
* other labels no longer cancel a running release chain ([01d14b0](https://github.com/nfdi4health/dsAnalysis/commit/01d14b052f098d42bc64a9128df016119c59e6d0))
* pathing and clean-up ([a7466e2](https://github.com/nfdi4health/dsAnalysis/commit/a7466e2a2c0dfa803eee197f56f1200441a20700))
* plan template without a variables section ([3b30fa7](https://github.com/nfdi4health/dsAnalysis/commit/3b30fa78a399bc500361ca43dae1e80c0b919151))
* point to the nfdi4health repositories after the move ([d43da3f](https://github.com/nfdi4health/dsAnalysis/commit/d43da3f6b25b77f08127195ada286434727c00ee))
* R CMD check findings on Windows, Linux and macOS ([3ab1d48](https://github.com/nfdi4health/dsAnalysis/commit/3ab1d4814bda14d42e9bd8c814ceb033f5f2aff3))
* temp hard-coding branch ([9e28c24](https://github.com/nfdi4health/dsAnalysis/commit/9e28c24088ae363c3323d24e847ba0a1cda5ddbc))
* updated package dependency problem and snapshots ([8b9de02](https://github.com/nfdi4health/dsAnalysis/commit/8b9de02768e85a152adddb04035a3e68741e386e))

### Code Refactoring

* rename initMockdata() to initMockData() ([98f51d9](https://github.com/nfdi4health/dsAnalysis/commit/98f51d90ff0cf6e64eda59d2d4edac36c7d94104))
