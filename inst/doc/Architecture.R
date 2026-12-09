## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----dispatch-----------------------------------------------------------------
library(antitrust)
names(methods::getSlots("StructuralFit"))
methods::extends("AntitrustFit", "StructuralFit")
methods::extends("CES", "Logit")
methods::showMethods("simulate", classes = "AntitrustFit")

