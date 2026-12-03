message('Start background job')

library(ospsuite.bmlm)
library()

message('reload scenarios')
scenarioList <-
  ospsuite.reportingframework::createScenariosWrapped(
    projectConfiguration = projectConfiguration,
    scenarioNames = names(argListForJob[['scenarioList']])
  )

message('start optimization')
do.call(
  what = optimizeParameters,
  args = utils::modifyList(
    x = argListForJob,
    val = list(scenarioList = scenarioList)
  )
)
