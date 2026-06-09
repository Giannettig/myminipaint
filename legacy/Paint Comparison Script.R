library(readxl)
library(spacesXYZ)

## Data Load, LAB compute #####

armypainter_nolzur = read_excel("ComparisonInputs.xlsx", sheet = "Army Painter Nolzur's")
armypainter_warpaint = read_excel("ComparisonInputs.xlsx", sheet = "Army Painter Warpaints")
armypainter_nolzur$Lab = convertColor(t(col2rgb(paste("#",armypainter_nolzur$RGB, sep=""))/255),from="sRGB", to="Lab")
armypainter_warpaint$Lab = convertColor(t(col2rgb(paste("#",armypainter_warpaint$RGB, sep=""))/255),from="sRGB", to="Lab")

citadel_base = read_excel("ComparisonInputs.xlsx", sheet = "Citadel Base")
citadel_contrast = read_excel("ComparisonInputs.xlsx", sheet = "Citadel Contrast")
citadel_dry = read_excel("ComparisonInputs.xlsx", sheet = "Citadel Dry")
citadel_layer = read_excel("ComparisonInputs.xlsx", sheet = "Citadel Layer")
citadel_base$Lab = convertColor(t(col2rgb(paste("#",citadel_base$RGB, sep=""))/255),from="sRGB", to="Lab")
citadel_contrast$Lab = convertColor(t(col2rgb(paste("#",citadel_contrast$RGB, sep=""))/255),from="sRGB", to="Lab")
citadel_dry$Lab = convertColor(t(col2rgb(paste("#",citadel_dry$RGB, sep=""))/255),from="sRGB", to="Lab")
citadel_layer$Lab = convertColor(t(col2rgb(paste("#",citadel_layer$RGB, sep=""))/255),from="sRGB", to="Lab")

nocturna = read_excel("ComparisonInputs.xlsx", sheet = "Nocturna N-Paint")
nocturna$Lab = convertColor(t(col2rgb(paste("#",nocturna$RGB, sep=""))/255),from="sRGB", to="Lab")

p3 = read_excel("ComparisonInputs.xlsx", sheet = "Formula P3")
p3$Lab = convertColor(t(col2rgb(paste("#",p3$RGB, sep=""))/255),from="sRGB", to="Lab")

reaper_bones = read_excel("ComparisonInputs.xlsx", sheet = "Reaper MS Bones")
reaper_core = read_excel("ComparisonInputs.xlsx", sheet = "Reaper MS Core")
reaper_pathfinder = read_excel("ComparisonInputs.xlsx", sheet = "Reaper MS Pathfinder")
reaper_bones$Lab = convertColor(t(col2rgb(paste("#",reaper_bones$RGB, sep=""))/255),from="sRGB", to="Lab")
reaper_core$Lab = convertColor(t(col2rgb(paste("#",reaper_core$RGB, sep=""))/255),from="sRGB", to="Lab")
reaper_pathfinder$Lab = convertColor(t(col2rgb(paste("#",reaper_pathfinder$RGB, sep=""))/255),from="sRGB", to="Lab")

s75_fantasy = read_excel("ComparisonInputs.xlsx", sheet = "Scale75 Fantasy & Games")
s75_scalecolor = read_excel("ComparisonInputs.xlsx", sheet = "Scale75 ScaleColor")
s75_warfront = read_excel("ComparisonInputs.xlsx", sheet = "Scale75 WarFront")
s75_fantasy$Lab = convertColor(t(col2rgb(paste("#",s75_fantasy$RGB, sep=""))/255),from="sRGB", to="Lab")
s75_scalecolor$Lab = convertColor(t(col2rgb(paste("#",s75_scalecolor$RGB, sep=""))/255),from="sRGB", to="Lab")
s75_warfront$Lab = convertColor(t(col2rgb(paste("#",s75_warfront$RGB, sep=""))/255),from="sRGB", to="Lab")

vallejo_fantasy = read_excel("ComparisonInputs.xlsx", sheet = "Vallejo Fantasy Pro")
vallejo_game = read_excel("ComparisonInputs.xlsx", sheet = "Vallejo Game Color")
vallejo_mecha = read_excel("ComparisonInputs.xlsx", sheet = "Vallejo Mecha Color")
vallejo_model = read_excel("ComparisonInputs.xlsx", sheet = "Vallejo Model Color")
vallejo_fantasy$Lab = convertColor(t(col2rgb(paste("#",vallejo_fantasy$RGB, sep=""))/255),from="sRGB", to="Lab")
vallejo_game$Lab = convertColor(t(col2rgb(paste("#",vallejo_game$RGB, sep=""))/255),from="sRGB", to="Lab")
vallejo_mecha$Lab = convertColor(t(col2rgb(paste("#",vallejo_mecha$RGB, sep=""))/255),from="sRGB", to="Lab")
vallejo_model$Lab = convertColor(t(col2rgb(paste("#",vallejo_model$RGB, sep=""))/255),from="sRGB", to="Lab")

## Distance Matrices ####

APnolzur_APwarpaint = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Cbase = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_base$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Ccontrast = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Cdry = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_dry$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Clayer = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_layer$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Nocturna = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(nocturna$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_P3 = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Rbones = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Rcore = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Rpfinder = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Sfantasy = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Sscalecol = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Swarfront = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Vfantasy = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Vgame = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Vmecha = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APnolzur_Vmodel = t(sapply(as.list(as.data.frame(t(armypainter_nolzur$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

APwarpaint_Cbase = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_base$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Ccontrast = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Cdry = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_dry$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Clayer = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_layer$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Nocturna = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(nocturna$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_P3 = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Rbones = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Rcore = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Rpfinder = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Sfantasy = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Sscalecol = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Swarfront = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Vfantasy = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Vgame = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Vmecha = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
APwarpaint_Vmodel = t(sapply(as.list(as.data.frame(t(armypainter_warpaint$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Cbase_Ccontrast = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Cdry = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_dry$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Clayer = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_layer$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Nocturna = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(nocturna$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_P3 = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Rbones = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Rcore = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Rpfinder = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Sfantasy = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Sscalecol = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Swarfront = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Vfantasy = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Vgame  = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Vmecha = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cbase_Vmodel = t(sapply(as.list(as.data.frame(t(citadel_base$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Ccontrast_Cdry = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_dry$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Clayer = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_layer$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Nocturna = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(nocturna$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_P3 = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Rbones = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Rcore = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Rpfinder = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Sfantasy = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Sscalecol = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Swarfront = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Vfantasy = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Vgame = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Vmecha = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Ccontrast_Vmodel = t(sapply(as.list(as.data.frame(t(citadel_contrast$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Cdry_Clayer = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(citadel_layer$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Nocturna = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(nocturna$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_P3 = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Rbones = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Rcore = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Rpfinder = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Sfantasy = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Sscalecol = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Swarfront = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Vfantasy = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Vgame = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Vmecha = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Cdry_Vmodel = t(sapply(as.list(as.data.frame(t(citadel_dry$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Clayer_Nocturna = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(nocturna$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_P3 = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Rbones = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Rcore = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Rpfinder = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Sfantasy = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Sscalecol = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Swarfront = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Vfantasy = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Vgame = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Vmecha = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Clayer_Vmodel = t(sapply(as.list(as.data.frame(t(citadel_layer$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Nocturna_P3 = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(p3$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Rbones = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Rcore = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Rpfinder = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Sfantasy = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Sscalecol = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Swarfront = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Vfantasy  = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Vgame = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Vmecha  = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Nocturna_Vmodel  = t(sapply(as.list(as.data.frame(t(nocturna$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

P3_Rbones = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_bones$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Rcore = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Rpfinder = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Sfantasy = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Sscalecol = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Swarfront = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Vfantasy = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Vgame = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Vmecha = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
P3_Vmodel = t(sapply(as.list(as.data.frame(t(p3$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Rbones_Rcore = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_core$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Rpfinder = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Sfantasy = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Sscalecol = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Swarfront = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Vfantasy = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Vgame = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Vmecha = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rbones_Vmodel = t(sapply(as.list(as.data.frame(t(reaper_bones$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Rcore_Rpfinder = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Sfantasy = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Sscalecol = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Swarfront = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Vfantasy = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Vgame = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Vmecha = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rcore_Vmodel = t(sapply(as.list(as.data.frame(t(reaper_core$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Rpfinder_Sfantasy = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rpfinder_Sscalecol = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rpfinder_Swarfront = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rpfinder_Vfantasy = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rpfinder_Vgame = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rpfinder_Vmecha = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Rpfinder_Vmodel = t(sapply(as.list(as.data.frame(t(reaper_pathfinder$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Sfantasy_Sscalecol = t(sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sfantasy_Swarfront = t(sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sfantasy_Vfantasy = t(sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sfantasy_Vgame = t(sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sfantasy_Vmecha = t(sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sfantasy_Vmodel = t(sapply(as.list(as.data.frame(t(s75_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Sscalecol_Swarfront = t(sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),function(x) sapply(as.list(as.data.frame(t(s75_warfront$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sscalecol_Vfantasy = t(sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sscalecol_Vgame = t(sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sscalecol_Vmecha = t(sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Sscalecol_Vmodel = t(sapply(as.list(as.data.frame(t(s75_scalecolor$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Swarfront_Vfantasy = t(sapply(as.list(as.data.frame(t(s75_warfront$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Swarfront_Vgame = t(sapply(as.list(as.data.frame(t(s75_warfront$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Swarfront_Vmecha = t(sapply(as.list(as.data.frame(t(s75_warfront$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Swarfront_Vmodel = t(sapply(as.list(as.data.frame(t(s75_warfront$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Vfantasy_Vgame = t(sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_game$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Vfantasy_Vmecha = t(sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Vfantasy_Vmodel = t(sapply(as.list(as.data.frame(t(vallejo_fantasy$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Vgame_Vmecha = t(sapply(as.list(as.data.frame(t(vallejo_game$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),DeltaE, Lab2 = x ,metric=2000 )))
Vgame_Vmodel = t(sapply(as.list(as.data.frame(t(vallejo_game$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Vmecha_Vmodel = t(sapply(as.list(as.data.frame(t(vallejo_mecha$Lab))),function(x) sapply(as.list(as.data.frame(t(vallejo_model$Lab))),DeltaE, Lab2 = x ,metric=2000 )))

Vmodel_Vmecha = t(Vmecha_Vmodel)
Vmodel_Vgame = t(Vgame_Vmodel)
Vmodel_Vfantasy = t(Vfantasy_Vmodel)
Vmodel_Swarfront = t(Swarfront_Vmodel)
Vmodel_Sscalecol = t(Sscalecol_Vmodel)
Vmodel_Sfantasy = t(Sfantasy_Vmodel)
Vmodel_Rpfinder = t(Rpfinder_Vmodel)
Vmodel_Rcore = t(Rcore_Vmodel)
Vmodel_Rbones = t(Rbones_Vmodel)
Vmodel_P3 = t(P3_Vmodel)
Vmodel_Nocturna = t(Nocturna_Vmodel)
Vmodel_Clayer = t(Clayer_Vmodel)
Vmodel_Cdry = t(Cdry_Vmodel)
Vmodel_Ccontrast = t(Ccontrast_Vmodel)
Vmodel_Cbase = t(Cbase_Vmodel)
Vmodel_APwarpaint = t(APwarpaint_Vmodel)
Vmodel_APnolzur = t(APnolzur_Vmodel)

Vmecha_Vgame = t(Vgame_Vmecha)
Vmecha_Vfantasy = t(Vfantasy_Vmecha)
Vmecha_Swarfront = t(Swarfront_Vmecha)
Vmecha_Sscalecol = t(Sscalecol_Vmecha)
Vmecha_Sfantasy = t(Sfantasy_Vmecha)
Vmecha_Rpfinder = t(Rpfinder_Vmecha)
Vmecha_Rcore = t(Rcore_Vmecha)
Vmecha_Rbones = t(Rbones_Vmecha)
Vmecha_P3 = t(P3_Vmecha)
Vmecha_Nocturna = t(Nocturna_Vmecha)
Vmecha_Clayer = t(Clayer_Vmecha)
Vmecha_Cdry = t(Cdry_Vmecha)
Vmecha_Ccontrast = t(Ccontrast_Vmecha)
Vmecha_Cbase = t(Cbase_Vmecha)
Vmecha_APwarpaint = t(APwarpaint_Vmecha)
Vmecha_APnolzur = t(APnolzur_Vmecha)

Vgame_Vfantasy = t(Vfantasy_Vgame)
Vgame_Swarfront = t(Swarfront_Vgame)
Vgame_Sscalecol = t(Sscalecol_Vgame)
Vgame_Sfantasy = t(Sfantasy_Vgame)
Vgame_Rpfinder = t(Rpfinder_Vgame)
Vgame_Rcore = t(Rcore_Vgame)
Vgame_Rbones = t(Rbones_Vgame)
Vgame_P3 = t(P3_Vgame)
Vgame_Nocturna = t(Nocturna_Vgame)
Vgame_Clayer = t(Clayer_Vgame)
Vgame_Cdry = t(Cdry_Vgame)
Vgame_Ccontrast = t(Ccontrast_Vgame)
Vgame_Cbase = t(Cbase_Vgame)
Vgame_APwarpaint = t(APwarpaint_Vgame)
Vgame_APnolzur = t(APnolzur_Vgame)

Vfantasy_Swarfront = t(Swarfront_Vfantasy)
Vfantasy_Sscalecol = t(Sscalecol_Vfantasy)
Vfantasy_Sfantasy = t(Sfantasy_Vfantasy)
Vfantasy_Rpfinder = t(Rpfinder_Vfantasy)
Vfantasy_Rcore = t(Rcore_Vfantasy)
Vfantasy_Rbones = t(Rbones_Vfantasy)
Vfantasy_P3 = t(P3_Vfantasy)
Vfantasy_Nocturna = t(Nocturna_Vfantasy)
Vfantasy_Clayer = t(Clayer_Vfantasy)
Vfantasy_Cdry = t(Cdry_Vfantasy)
Vfantasy_Ccontrast = t(Ccontrast_Vfantasy)
Vfantasy_Cbase = t(Cbase_Vfantasy)
Vfantasy_APwarpaint = t(APwarpaint_Vfantasy)
Vfantasy_APnolzur = t(APnolzur_Vfantasy)

Swarfront_Sscalecol = t(Sscalecol_Swarfront)
Swarfront_Sfantasy = t(Sfantasy_Swarfront)
Swarfront_Rpfinder = t(Rpfinder_Swarfront)
Swarfront_Rcore = t(Rcore_Swarfront)
Swarfront_Rbones = t(Rbones_Swarfront)
Swarfront_P3 = t(P3_Swarfront)
Swarfront_Nocturna = t(Nocturna_Swarfront)
Swarfront_Clayer = t(Clayer_Swarfront)
Swarfront_Cdry = t(Cdry_Swarfront)
Swarfront_Ccontrast = t(Ccontrast_Swarfront)
Swarfront_Cbase = t(Cbase_Swarfront)
Swarfront_APwarpaint = t(APwarpaint_Swarfront)
Swarfront_APnolzur = t(APnolzur_Swarfront)

Sscalecol_Sfantasy = t(Sfantasy_Sscalecol)
Sscalecol_Rpfinder = t(Rpfinder_Sscalecol)
Sscalecol_Rcore = t(Rcore_Sscalecol)
Sscalecol_Rbones = t(Rbones_Sscalecol)
Sscalecol_P3 = t(P3_Sscalecol)
Sscalecol_Nocturna = t(Nocturna_Sscalecol)
Sscalecol_Clayer = t(Clayer_Sscalecol)
Sscalecol_Cdry = t(Cdry_Sscalecol)
Sscalecol_Ccontrast = t(Ccontrast_Sscalecol)
Sscalecol_Cbase = t(Cbase_Sscalecol)
Sscalecol_APwarpaint = t(APwarpaint_Sscalecol)
Sscalecol_APnolzur = t(APnolzur_Sscalecol)

Sfantasy_Rpfinder = t(Rpfinder_Sfantasy)
Sfantasy_Rcore = t(Rcore_Sfantasy)
Sfantasy_Rbones = t(Rbones_Sfantasy)
Sfantasy_P3 = t(P3_Sfantasy)
Sfantasy_Nocturna = t(Nocturna_Sfantasy)
Sfantasy_Clayer = t(Clayer_Sfantasy)
Sfantasy_Cdry = t(Cdry_Sfantasy)
Sfantasy_Ccontrast = t(Ccontrast_Sfantasy)
Sfantasy_Cbase = t(Cbase_Sfantasy)
Sfantasy_APwarpaint = t(APwarpaint_Sfantasy)
Sfantasy_APnolzur = t(APnolzur_Sfantasy)

Rpfinder_Rcore = t(Rcore_Rpfinder)
Rpfinder_Rbones = t(Rbones_Rpfinder)
Rpfinder_P3 = t(P3_Rpfinder)
Rpfinder_Nocturna = t(Nocturna_Rpfinder)
Rpfinder_Clayer = t(Clayer_Rpfinder)
Rpfinder_Cdry = t(Cdry_Rpfinder)
Rpfinder_Ccontrast = t(Ccontrast_Rpfinder)
Rpfinder_Cbase = t(Cbase_Rpfinder)
Rpfinder_APwarpaint = t(APwarpaint_Rpfinder)
Rpfinder_APnolzur = t(APnolzur_Rpfinder)

Rcore_Rbones = t(Rbones_Rcore)
Rcore_P3 = t(P3_Rcore)
Rcore_Nocturna = t(Nocturna_Rcore)
Rcore_Clayer = t(Clayer_Rcore)
Rcore_Cdry = t(Cdry_Rcore)
Rcore_Ccontrast = t(Ccontrast_Rcore)
Rcore_Cbase = t(Cbase_Rcore)
Rcore_APwarpaint = t(APwarpaint_Rcore)
Rcore_APnolzur = t(APnolzur_Rcore)

Rbones_P3 = t(P3_Rbones)
Rbones_Nocturna = t(Nocturna_Rbones)
Rbones_Clayer = t(Clayer_Rbones)
Rbones_Cdry = t(Cdry_Rbones)
Rbones_Ccontrast = t(Ccontrast_Rbones)
Rbones_Cbase = t(Cbase_Rbones)
Rbones_APwarpaint = t(APwarpaint_Rbones)
Rbones_APnolzur = t(APnolzur_Rbones)

P3_Nocturna = t(Nocturna_P3)
P3_Clayer = t(Clayer_P3)
P3_Cdry = t(Cdry_P3)
P3_Ccontrast = t(Ccontrast_P3)
P3_Cbase = t(Cbase_P3)
P3_APwarpaint = t(APwarpaint_P3)
P3_APnolzur = t(APnolzur_P3)

Nocturna_Clayer = t(Clayer_Nocturna)
Nocturna_Cdry = t(Cdry_Nocturna)
Nocturna_Ccontrast = t(Ccontrast_Nocturna)
Nocturna_Cbase = t(Cbase_Nocturna)
Nocturna_APwarpaint = t(APwarpaint_Nocturna)
Nocturna_APnolzur = t(APnolzur_Nocturna)

Clayer_Cdry = t(Cdry_Clayer)
Clayer_Ccontrast = t(Ccontrast_Clayer)
Clayer_Cbase = t(Cbase_Clayer)
Clayer_APwarpaint = t(APwarpaint_Clayer)
Clayer_APnolzur = t(APnolzur_Clayer)

Cdry_Ccontrast = t(Ccontrast_Cdry)
Cdry_Cbase = t(Cbase_Cdry)
Cdry_APwarpaint = t(APwarpaint_Cdry)
Cdry_APnolzur = t(APnolzur_Cdry)

Ccontrast_Cbase = t(Cbase_Ccontrast)
Ccontrast_APwarpaint = t(APwarpaint_Ccontrast)
Ccontrast_APnolzur = t(APnolzur_Ccontrast)

Cbase_APwarpaint = t(APwarpaint_Cbase)
Cbase_APnolzur = t(APnolzur_Cbase)

APwarpaint_APnolzur = t(APnolzur_APwarpaint)


## Armypainter Nolzur's ####

armypainter_nolzur = as.data.frame(armypainter_nolzur)

# armypainter_nolzur$APnolzurRGB = armypainter_nolzur$APnolzurColor = armypainter_nolzur$APnolzurDE = NA
armypainter_nolzur$APwarpaintRGB = armypainter_nolzur$APwarpaintColor = armypainter_nolzur$APwarpaintCode = armypainter_nolzur$APwarpaintDE = NA
armypainter_nolzur$CbaseRGB = armypainter_nolzur$CbaseColor = armypainter_nolzur$CbaseDE = NA
armypainter_nolzur$CcontrastRGBlow = armypainter_nolzur$CcontrastRGB = armypainter_nolzur$CcontrastRGBhigh = armypainter_nolzur$CcontrastColor = armypainter_nolzur$CcontrastDE = NA
armypainter_nolzur$CdryRGB = armypainter_nolzur$CdryColor = armypainter_nolzur$CdryDE = NA
armypainter_nolzur$ClayerRGB = armypainter_nolzur$ClayerColor = armypainter_nolzur$ClayerDE = NA
armypainter_nolzur$NocturnaRGB = armypainter_nolzur$NocturnaColor = armypainter_nolzur$NocturnaCode = armypainter_nolzur$NocturnaDE = NA
armypainter_nolzur$P3RGB = armypainter_nolzur$P3Color = armypainter_nolzur$P3Code = armypainter_nolzur$P3DE = NA
armypainter_nolzur$RbonesRGB = armypainter_nolzur$RbonesColor = armypainter_nolzur$RbonesCode = armypainter_nolzur$RbonesDE =NA
armypainter_nolzur$RcoreRGB = armypainter_nolzur$RcoreColor = armypainter_nolzur$RcoreCode = armypainter_nolzur$RcoreDE = NA
armypainter_nolzur$RpfinderRGB = armypainter_nolzur$RpfinderColor = armypainter_nolzur$RpfinderCode = armypainter_nolzur$RpfinderDE = NA
armypainter_nolzur$SfantasyRGB = armypainter_nolzur$SfantasyColor = armypainter_nolzur$SfantasyCode = armypainter_nolzur$SfantasyDE = NA
armypainter_nolzur$SscalecolRGB = armypainter_nolzur$SscalecolColor = armypainter_nolzur$SscalecolCode = armypainter_nolzur$SscalecolDE = NA
armypainter_nolzur$SwarfrontRGB = armypainter_nolzur$SwarfrontColor = armypainter_nolzur$SwarfrontCode = armypainter_nolzur$SwarfrontDE = NA
armypainter_nolzur$VfantasyRGB = armypainter_nolzur$VfantasyColor = armypainter_nolzur$VfantasyCode = armypainter_nolzur$VfantasyDE = NA
armypainter_nolzur$VgameRGB = armypainter_nolzur$VgameColor = armypainter_nolzur$VgameCode = armypainter_nolzur$VgameDE = NA
armypainter_nolzur$VmechaRGB = armypainter_nolzur$VmechaColor = armypainter_nolzur$VmechaCode = armypainter_nolzur$VmechaDE = NA
armypainter_nolzur$VmodelRGB = armypainter_nolzur$VmodelColor = armypainter_nolzur$VmodelCode = armypainter_nolzur$VmodelDE = NA

for(i in 1:dim(armypainter_nolzur)[1]){
  # j_APnolzur = which.min(APnolzur_APnolzur[i,])
  # if(APnolzur_APnolzur[i,j_APnolzur]<5){
  #   armypainter_nolzur$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; armypainter_nolzur$APnolzurColor[i] = armypainter_nolzur$Color
  # }
  
  j_APwarpaint = which.min(APnolzur_APwarpaint[i,])[1]
  if(APnolzur_APwarpaint[i,j_APwarpaint]<5){
    armypainter_nolzur$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; armypainter_nolzur$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; armypainter_nolzur$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    armypainter_nolzur$APwarpaintDE[i] = APnolzur_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(APnolzur_Cbase[i,])[1]
  if(APnolzur_Cbase[i,j_Cbase]<5){
    armypainter_nolzur$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; armypainter_nolzur$CbaseColor[i] = citadel_base$Color[j_Cbase]
    armypainter_nolzur$CbaseDE[i] = APnolzur_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(APnolzur_Ccontrast[i,])[1]
  if(APnolzur_Ccontrast[i,j_Ccontrast]<5){
    armypainter_nolzur$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; armypainter_nolzur$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; armypainter_nolzur$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; armypainter_nolzur$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    armypainter_nolzur$CcontrastDE[i] = APnolzur_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(APnolzur_Cdry[i,])[1]
  if(APnolzur_Cdry[i,j_Cdry]<5){
    armypainter_nolzur$CdryRGB[i] = citadel_contrast$RGB[j_Cdry]; armypainter_nolzur$CdryColor[i] = citadel_dry$Color[j_Cdry]
    armypainter_nolzur$CdryDE[i] = APnolzur_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(APnolzur_Clayer[i,])[1]
  if(APnolzur_Clayer[i,j_Clayer]<5){
    armypainter_nolzur$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; armypainter_nolzur$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    armypainter_nolzur$ClayerDE[i] = APnolzur_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(APnolzur_Nocturna[i,])[1]
  if(APnolzur_Nocturna[i,j_Nocturna]<5){
    armypainter_nolzur$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; armypainter_nolzur$NocturnaColor[i] = nocturna$Color[j_Nocturna]; armypainter_nolzur$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    armypainter_nolzur$NocturnaDE[i] = APnolzur_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(APnolzur_P3[i,])[1]
  if(APnolzur_P3[i,j_P3]<5){
    armypainter_nolzur$P3RGB[i] = p3$RGB[j_P3]; armypainter_nolzur$P3Color[i] = p3$Color[j_P3]; armypainter_nolzur$P3Code[i] = p3$Code[j_P3]
    armypainter_nolzur$P3DE[i] = APnolzur_P3[i,j_P3]
  }
  
  j_Rbones = which.min(APnolzur_Rbones[i,])[1]
  if(APnolzur_Rbones[i,j_Rbones]<5){
    armypainter_nolzur$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; armypainter_nolzur$RbonesColor[i] = reaper_bones$Color[j_Rbones]; armypainter_nolzur$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    armypainter_nolzur$RbonesDE[i] = APnolzur_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(APnolzur_Rcore[i,])[1]
  if(APnolzur_Rcore[i,j_Rcore]<5){
    armypainter_nolzur$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; armypainter_nolzur$RcoreColor[i] = reaper_core$Color[j_Rcore]; armypainter_nolzur$RcoreCode[i] = reaper_core$Code[j_Rcore]
    armypainter_nolzur$RcoreDE[i] = APnolzur_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(APnolzur_Rpfinder[i,])[1]
  if(APnolzur_Rpfinder[i,j_Rpfinder]<5){
    armypainter_nolzur$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; armypainter_nolzur$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; armypainter_nolzur$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    armypainter_nolzur$RpfinderDE[i] = APnolzur_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(APnolzur_Sfantasy[i,])[1]
  if(APnolzur_Sfantasy[i,j_Sfantasy]<5){
    armypainter_nolzur$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; armypainter_nolzur$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; armypainter_nolzur$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    armypainter_nolzur$SfantasyDE[i] = APnolzur_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(APnolzur_Sscalecol[i,])[1]
  if(APnolzur_Sscalecol[i,j_Sscalecol]<5){
    armypainter_nolzur$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; armypainter_nolzur$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; armypainter_nolzur$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    armypainter_nolzur$SscalecolDE[i] = APnolzur_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(APnolzur_Swarfront[i,])[1]
  if(APnolzur_Swarfront[i,j_Swarfront]<5){
    armypainter_nolzur$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; armypainter_nolzur$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; armypainter_nolzur$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    armypainter_nolzur$SwarfrontDE[i] = APnolzur_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(APnolzur_Vfantasy[i,])[1]
  if(APnolzur_Vfantasy[i,j_Vfantasy]<5){
    armypainter_nolzur$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; armypainter_nolzur$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; armypainter_nolzur$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    armypainter_nolzur$VfantasyDE[i] = APnolzur_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(APnolzur_Vgame[i,])[1]
  if(APnolzur_Vgame[i,j_Vgame]<5){
    armypainter_nolzur$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; armypainter_nolzur$VgameColor[i] = vallejo_game$Color[j_Vgame]; armypainter_nolzur$VgameCode[i] = vallejo_game$Code[j_Vgame]
    armypainter_nolzur$VgameDE[i] = APnolzur_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(APnolzur_Vmecha[i,])[1]
  if(APnolzur_Vmecha[i,j_Vmecha]<5){
    armypainter_nolzur$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; armypainter_nolzur$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; armypainter_nolzur$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    armypainter_nolzur$VmechaDE[i] = APnolzur_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(APnolzur_Vmodel[i,])[1]
  if(APnolzur_Vmodel[i,j_Vmodel]<5){
    armypainter_nolzur$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; armypainter_nolzur$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; armypainter_nolzur$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    armypainter_nolzur$VmodelDE[i] = APnolzur_Vmodel[i,j_Vmodel]
  }
}

index = cbind(
  # armypainter_nolzur$APnolzurDE,
  armypainter_nolzur$APwarpaintDE,
  armypainter_nolzur$CbaseDE,
  armypainter_nolzur$CcontrastDE,
  armypainter_nolzur$CdryDE,
  armypainter_nolzur$ClayerDE,
  armypainter_nolzur$NocturnaDE,
  armypainter_nolzur$P3DE,
  armypainter_nolzur$RbonesDE,
  armypainter_nolzur$RcoreDE,
  armypainter_nolzur$RpfinderDE,
  armypainter_nolzur$SfantasyDE,
  armypainter_nolzur$SscalecolDE,
  armypainter_nolzur$SwarfrontDE,
  armypainter_nolzur$VfantasyDE,
  armypainter_nolzur$VgameDE,
  armypainter_nolzur$VmechaDE,
  armypainter_nolzur$VmodelDE
)
armypainter_nolzur$UniqueIndex = rowSums(5-index,na.rm = T)

write.table(armypainter_nolzur,"armypainter_nolzur.csv",sep=",",row.names = F,na = "")


## Armypainter Warpaint ####

armypainter_warpaint = as.data.frame(armypainter_warpaint)

armypainter_warpaint$APnolzurRGB = armypainter_warpaint$APnolzurColor = armypainter_warpaint$APnolzurDE = NA
# armypainter_warpaint$APwarpaintRGB = armypainter_warpaint$APwarpaintColor = armypainter_warpaint$APwarpaintCode = armypainter_warpaint$APwarpaintDE = NA
armypainter_warpaint$CbaseRGB = armypainter_warpaint$CbaseColor = armypainter_warpaint$CbaseDE = NA
armypainter_warpaint$CcontrastRGBlow = armypainter_warpaint$CcontrastRGB = armypainter_warpaint$CcontrastRGBhigh = armypainter_warpaint$CcontrastColor = armypainter_warpaint$CcontrastDE = NA
armypainter_warpaint$CdryRGB = armypainter_warpaint$CdryColor = armypainter_warpaint$CdryDE = NA
armypainter_warpaint$ClayerRGB = armypainter_warpaint$ClayerColor = armypainter_warpaint$ClayerDE = NA
armypainter_warpaint$NocturnaRGB = armypainter_warpaint$NocturnaColor = armypainter_warpaint$NocturnaCode = armypainter_warpaint$NocturnaDE = NA
armypainter_warpaint$P3RGB = armypainter_warpaint$P3Color = armypainter_warpaint$P3Code = armypainter_warpaint$P3DE = NA
armypainter_warpaint$RbonesRGB = armypainter_warpaint$RbonesColor = armypainter_warpaint$RbonesCode = armypainter_warpaint$RbonesDE =NA
armypainter_warpaint$RcoreRGB = armypainter_warpaint$RcoreColor = armypainter_warpaint$RcoreCode = armypainter_warpaint$RcoreDE = NA
armypainter_warpaint$RpfinderRGB = armypainter_warpaint$RpfinderColor = armypainter_warpaint$RpfinderCode = armypainter_warpaint$RpfinderDE = NA
armypainter_warpaint$SfantasyRGB = armypainter_warpaint$SfantasyColor = armypainter_warpaint$SfantasyCode = armypainter_warpaint$SfantasyDE = NA
armypainter_warpaint$SscalecolRGB = armypainter_warpaint$SscalecolColor = armypainter_warpaint$SscalecolCode = armypainter_warpaint$SscalecolDE = NA
armypainter_warpaint$SwarfrontRGB = armypainter_warpaint$SwarfrontColor = armypainter_warpaint$SwarfrontCode = armypainter_warpaint$SwarfrontDE = NA
armypainter_warpaint$VfantasyRGB = armypainter_warpaint$VfantasyColor = armypainter_warpaint$VfantasyCode = armypainter_warpaint$VfantasyDE = NA
armypainter_warpaint$VgameRGB = armypainter_warpaint$VgameColor = armypainter_warpaint$VgameCode = armypainter_warpaint$VgameDE = NA
armypainter_warpaint$VmechaRGB = armypainter_warpaint$VmechaColor = armypainter_warpaint$VmechaCode = armypainter_warpaint$VmechaDE = NA
armypainter_warpaint$VmodelRGB = armypainter_warpaint$VmodelColor = armypainter_warpaint$VmodelCode = armypainter_warpaint$VmodelDE = NA

for(i in 1:dim(armypainter_warpaint)[1]){
  j_APnolzur = which.min(APwarpaint_APnolzur[i,])
  if(APwarpaint_APnolzur[i,j_APnolzur]<5){
    armypainter_warpaint$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; armypainter_warpaint$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    armypainter_warpaint$APnolzurDE[i] = APwarpaint_APnolzur[i,j_APnolzur]
  }
  
  # j_APwarpaint = which.min(APwarpaint_APwarpaint[i,])[1]
  # if(APwarpaint_APwarpaint[i,j_APwarpaint]<5){
  #   armypainter_warpaint$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; armypainter_warpaint$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; armypainter_warpaint$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
  #   armypainter_warpaint$APwarpaintDE[i] = APwarpaint_APwarpaint[i,j_APwarpaint]
  # }
  
  j_Cbase = which.min(APwarpaint_Cbase[i,])[1]
  if(APwarpaint_Cbase[i,j_Cbase]<5){
    armypainter_warpaint$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; armypainter_warpaint$CbaseColor[i] = citadel_base$Color[j_Cbase]
    armypainter_warpaint$CbaseDE[i] = APwarpaint_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(APwarpaint_Ccontrast[i,])[1]
  if(APwarpaint_Ccontrast[i,j_Ccontrast]<5){
    armypainter_warpaint$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; armypainter_warpaint$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; armypainter_warpaint$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; armypainter_warpaint$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    armypainter_warpaint$CcontrastDE[i] = APwarpaint_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(APwarpaint_Cdry[i,])[1]
  if(APwarpaint_Cdry[i,j_Cdry]<5){
    armypainter_warpaint$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; armypainter_warpaint$CdryColor[i] = citadel_dry$Color[j_Cdry]
    armypainter_warpaint$CdryDE[i] = APwarpaint_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(APwarpaint_Clayer[i,])[1]
  if(APwarpaint_Clayer[i,j_Clayer]<5){
    armypainter_warpaint$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; armypainter_warpaint$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    armypainter_warpaint$ClayerDE[i] = APwarpaint_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(APwarpaint_Nocturna[i,])[1]
  if(APwarpaint_Nocturna[i,j_Nocturna]<5){
    armypainter_warpaint$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; armypainter_warpaint$NocturnaColor[i] = nocturna$Color[j_Nocturna]; armypainter_warpaint$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    armypainter_warpaint$NocturnaDE[i] = APwarpaint_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(APwarpaint_P3[i,])[1]
  if(APwarpaint_P3[i,j_P3]<5){
    armypainter_warpaint$P3RGB[i] = p3$RGB[j_P3]; armypainter_warpaint$P3Color[i] = p3$Color[j_P3]; armypainter_warpaint$P3Code[i] = p3$Code[j_P3]
    armypainter_warpaint$P3DE[i] = APwarpaint_P3[i,j_P3]
  }

  j_Rbones = which.min(APwarpaint_Rbones[i,])[1]
  if(APwarpaint_Rbones[i,j_Rbones]<5){
    armypainter_warpaint$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; armypainter_warpaint$RbonesColor[i] = reaper_bones$Color[j_Rbones]; armypainter_warpaint$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    armypainter_warpaint$RbonesDE[i] = APwarpaint_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(APwarpaint_Rcore[i,])[1]
  if(APwarpaint_Rcore[i,j_Rcore]<5){
    armypainter_warpaint$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; armypainter_warpaint$RcoreColor[i] = reaper_core$Color[j_Rcore]; armypainter_warpaint$RcoreCode[i] = reaper_core$Code[j_Rcore]
    armypainter_warpaint$RcoreDE[i] = APwarpaint_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(APwarpaint_Rpfinder[i,])[1]
  if(APwarpaint_Rpfinder[i,j_Rpfinder]<5){
    armypainter_warpaint$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; armypainter_warpaint$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; armypainter_warpaint$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    armypainter_warpaint$RpfinderDE[i] = APwarpaint_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(APwarpaint_Sfantasy[i,])[1]
  if(APwarpaint_Sfantasy[i,j_Sfantasy]<5){
    armypainter_warpaint$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; armypainter_warpaint$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; armypainter_warpaint$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    armypainter_warpaint$SfantasyDE[i] = APwarpaint_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(APwarpaint_Sscalecol[i,])[1]
  if(APwarpaint_Sscalecol[i,j_Sscalecol]<5){
    armypainter_warpaint$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; armypainter_warpaint$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; armypainter_warpaint$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    armypainter_warpaint$SscalecolDE[i] = APwarpaint_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(APwarpaint_Swarfront[i,])[1]
  if(APwarpaint_Swarfront[i,j_Swarfront]<5){
    armypainter_warpaint$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; armypainter_warpaint$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; armypainter_warpaint$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    armypainter_warpaint$SwarfrontDE[i] = APwarpaint_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(APwarpaint_Vfantasy[i,])[1]
  if(APwarpaint_Vfantasy[i,j_Vfantasy]<5){
    armypainter_warpaint$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; armypainter_warpaint$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; armypainter_warpaint$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    armypainter_warpaint$VfantasyDE[i] = APwarpaint_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(APwarpaint_Vgame[i,])[1]
  if(APwarpaint_Vgame[i,j_Vgame]<5){
    armypainter_warpaint$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; armypainter_warpaint$VgameColor[i] = vallejo_game$Color[j_Vgame]; armypainter_warpaint$VgameCode[i] = vallejo_game$Code[j_Vgame]
    armypainter_warpaint$VgameDE[i] = APwarpaint_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(APwarpaint_Vmecha[i,])[1]
  if(APwarpaint_Vmecha[i,j_Vmecha]<5){
    armypainter_warpaint$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; armypainter_warpaint$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; armypainter_warpaint$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    armypainter_warpaint$VmechaDE[i] = APwarpaint_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(APwarpaint_Vmodel[i,])[1]
  if(APwarpaint_Vmodel[i,j_Vmodel]<5){
    armypainter_warpaint$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; armypainter_warpaint$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; armypainter_warpaint$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    armypainter_warpaint$VmodelDE[i] = APwarpaint_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  armypainter_warpaint$APnolzurDE,
  # armypainter_warpaint$APwarpaintDE,
  armypainter_warpaint$CbaseDE,
  armypainter_warpaint$CcontrastDE,
  armypainter_warpaint$CdryDE,
  armypainter_warpaint$ClayerDE,
  armypainter_warpaint$NocturnaDE,
  armypainter_warpaint$P3DE,
  armypainter_warpaint$RbonesDE,
  armypainter_warpaint$RcoreDE,
  armypainter_warpaint$RpfinderDE,
  armypainter_warpaint$SfantasyDE,
  armypainter_warpaint$SscalecolDE,
  armypainter_warpaint$SwarfrontDE,
  armypainter_warpaint$VfantasyDE,
  armypainter_warpaint$VgameDE,
  armypainter_warpaint$VmechaDE,
  armypainter_warpaint$VmodelDE
)
armypainter_warpaint$UniqueIndex = rowSums(5-index,na.rm = T)

write.table(armypainter_warpaint,"armypainter_warpaint.csv",sep=",",row.names = F,na = "")






## Citadel Base ####

citadel_base = as.data.frame(citadel_base)

citadel_base$APnolzurRGB = citadel_base$APnolzurColor = citadel_base$APnolzurDE = NA
citadel_base$APwarpaintRGB = citadel_base$APwarpaintColor = citadel_base$APwarpaintCode = citadel_base$APwarpaintDE = NA
# citadel_base$CbaseRGB = citadel_base$CbaseColor = citadel_base$CbaseDE = NA
citadel_base$CcontrastRGBlow = citadel_base$CcontrastRGB = citadel_base$CcontrastRGBhigh = citadel_base$CcontrastColor = citadel_base$CcontrastDE = NA
citadel_base$CdryRGB = citadel_base$CdryColor = citadel_base$CdryDE = NA
citadel_base$ClayerRGB = citadel_base$ClayerColor = citadel_base$ClayerDE = NA
citadel_base$NocturnaRGB = citadel_base$NocturnaColor = citadel_base$NocturnaCode = citadel_base$NocturnaDE = NA
citadel_base$P3RGB = citadel_base$P3Color = citadel_base$P3Code = citadel_base$P3DE = NA
citadel_base$RbonesRGB = citadel_base$RbonesColor = citadel_base$RbonesCode = citadel_base$RbonesDE =NA
citadel_base$RcoreRGB = citadel_base$RcoreColor = citadel_base$RcoreCode = citadel_base$RcoreDE = NA
citadel_base$RpfinderRGB = citadel_base$RpfinderColor = citadel_base$RpfinderCode = citadel_base$RpfinderDE = NA
citadel_base$SfantasyRGB = citadel_base$SfantasyColor = citadel_base$SfantasyCode = citadel_base$SfantasyDE = NA
citadel_base$SscalecolRGB = citadel_base$SscalecolColor = citadel_base$SscalecolCode = citadel_base$SscalecolDE = NA
citadel_base$SwarfrontRGB = citadel_base$SwarfrontColor = citadel_base$SwarfrontCode = citadel_base$SwarfrontDE = NA
citadel_base$VfantasyRGB = citadel_base$VfantasyColor = citadel_base$VfantasyCode = citadel_base$VfantasyDE = NA
citadel_base$VgameRGB = citadel_base$VgameColor = citadel_base$VgameCode = citadel_base$VgameDE = NA
citadel_base$VmechaRGB = citadel_base$VmechaColor = citadel_base$VmechaCode = citadel_base$VmechaDE = NA
citadel_base$VmodelRGB = citadel_base$VmodelColor = citadel_base$VmodelCode = citadel_base$VmodelDE = NA

for(i in 1:dim(citadel_base)[1]){
  j_APnolzur = which.min(Cbase_APnolzur[i,])
  if(Cbase_APnolzur[i,j_APnolzur]<5){
    citadel_base$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; citadel_base$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    citadel_base$APnolzurDE[i] = Cbase_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(Cbase_APwarpaint[i,])[1]
  if(Cbase_APwarpaint[i,j_APwarpaint]<5){
    citadel_base$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; citadel_base$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; citadel_base$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    citadel_base$APwarpaintDE[i] = Cbase_APwarpaint[i,j_APwarpaint]
  }

  # j_Cbase = which.min(Cbase_Cbase[i,])[1]
  # if(Cbase_Cbase[i,j_Cbase]<5){
  #   citadel_base$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; citadel_base$CbaseColor[i] = citadel_base$Color[j_Cbase]
  #   citadel_base$CbaseDE[i] = Cbase_Cbase[i,j_Cbase]
  # }

  j_Ccontrast = which.min(Cbase_Ccontrast[i,])[1]
  if(Cbase_Ccontrast[i,j_Ccontrast]<5){
    citadel_base$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; citadel_base$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; citadel_base$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; citadel_base$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    citadel_base$CcontrastDE[i] = Cbase_Ccontrast[i,j_Ccontrast]
  }

  j_Cdry = which.min(Cbase_Cdry[i,])[1]
  if(Cbase_Cdry[i,j_Cdry]<5){
    citadel_base$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; citadel_base$CdryColor[i] = citadel_dry$Color[j_Cdry]
    citadel_base$CdryDE[i] = Cbase_Cdry[i,j_Cdry]
  }

  j_Clayer = which.min(Cbase_Clayer[i,])[1]
  if(Cbase_Clayer[i,j_Clayer]<5){
    citadel_base$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; citadel_base$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    citadel_base$ClayerDE[i] = Cbase_Clayer[i,j_Clayer]
  }

  j_Nocturna = which.min(Cbase_Nocturna[i,])[1]
  if(Cbase_Nocturna[i,j_Nocturna]<5){
    citadel_base$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; citadel_base$NocturnaColor[i] = nocturna$Color[j_Nocturna]; citadel_base$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    citadel_base$NocturnaDE[i] = Cbase_Nocturna[i,j_Nocturna]
  }

  j_P3 = which.min(Cbase_P3[i,])[1]
  if(Cbase_P3[i,j_P3]<5){
    citadel_base$P3RGB[i] = p3$RGB[j_P3]; citadel_base$P3Color[i] = p3$Color[j_P3]; citadel_base$P3Code[i] = p3$Code[j_P3]
    citadel_base$P3DE[i] = Cbase_P3[i,j_P3]
  }

  j_Rbones = which.min(Cbase_Rbones[i,])[1]
  if(Cbase_Rbones[i,j_Rbones]<5){
    citadel_base$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; citadel_base$RbonesColor[i] = reaper_bones$Color[j_Rbones]; citadel_base$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    citadel_base$RbonesDE[i] = Cbase_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(Cbase_Rcore[i,])[1]
  if(Cbase_Rcore[i,j_Rcore]<5){
    citadel_base$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; citadel_base$RcoreColor[i] = reaper_core$Color[j_Rcore]; citadel_base$RcoreCode[i] = reaper_core$Code[j_Rcore]
    citadel_base$RcoreDE[i] = Cbase_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(Cbase_Rpfinder[i,])[1]
  if(Cbase_Rpfinder[i,j_Rpfinder]<5){
    citadel_base$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; citadel_base$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; citadel_base$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    citadel_base$RpfinderDE[i] = Cbase_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(Cbase_Sfantasy[i,])[1]
  if(Cbase_Sfantasy[i,j_Sfantasy]<5){
    citadel_base$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; citadel_base$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; citadel_base$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    citadel_base$SfantasyDE[i] = Cbase_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(Cbase_Sscalecol[i,])[1]
  if(Cbase_Sscalecol[i,j_Sscalecol]<5){
    citadel_base$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; citadel_base$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; citadel_base$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    citadel_base$SscalecolDE[i] = Cbase_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(Cbase_Swarfront[i,])[1]
  if(Cbase_Swarfront[i,j_Swarfront]<5){
    citadel_base$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; citadel_base$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; citadel_base$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    citadel_base$SwarfrontDE[i] = Cbase_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(Cbase_Vfantasy[i,])[1]
  if(Cbase_Vfantasy[i,j_Vfantasy]<5){
    citadel_base$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; citadel_base$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; citadel_base$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    citadel_base$VfantasyDE[i] = Cbase_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(Cbase_Vgame[i,])[1]
  if(Cbase_Vgame[i,j_Vgame]<5){
    citadel_base$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; citadel_base$VgameColor[i] = vallejo_game$Color[j_Vgame]; citadel_base$VgameCode[i] = vallejo_game$Code[j_Vgame]
    citadel_base$VgameDE[i] = Cbase_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(Cbase_Vmecha[i,])[1]
  if(Cbase_Vmecha[i,j_Vmecha]<5){
    citadel_base$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; citadel_base$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; citadel_base$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    citadel_base$VmechaDE[i] = Cbase_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(Cbase_Vmodel[i,])[1]
  if(Cbase_Vmodel[i,j_Vmodel]<5){
    citadel_base$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; citadel_base$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; citadel_base$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    citadel_base$VmodelDE[i] = Cbase_Vmodel[i,j_Vmodel]
  }
}

index = cbind(
  citadel_base$APnolzurDE,
  citadel_base$APwarpaintDE,
  # citadel_base$CbaseDE,
  citadel_base$CcontrastDE,
  citadel_base$CdryDE,
  citadel_base$ClayerDE,
  citadel_base$NocturnaDE,
  citadel_base$P3DE,
  citadel_base$RbonesDE,
  citadel_base$RcoreDE,
  citadel_base$RpfinderDE,
  citadel_base$SfantasyDE,
  citadel_base$SscalecolDE,
  citadel_base$SwarfrontDE,
  citadel_base$VfantasyDE,
  citadel_base$VgameDE,
  citadel_base$VmechaDE,
  citadel_base$VmodelDE
)
citadel_base$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(citadel_base,"citadel_base.csv",sep=",",row.names = F,na = "")

## Citadel Contrast ####

citadel_contrast = as.data.frame(citadel_contrast)

citadel_contrast$APnolzurRGB = citadel_contrast$APnolzurColor = citadel_contrast$APnolzurDE = NA
citadel_contrast$APwarpaintRGB = citadel_contrast$APwarpaintColor = citadel_contrast$APwarpaintCode = citadel_contrast$APwarpaintDE = NA
citadel_contrast$CbaseRGB = citadel_contrast$CbaseColor = citadel_contrast$CbaseDE = NA
# citadel_contrast$CcontrastRGBlow = citadel_contrast$CcontrastRGB = citadel_contrast$CcontrastRGBhigh = citadel_contrast$CcontrastColor = citadel_contrast$CcontrastDE = NA
citadel_contrast$CdryRGB = citadel_contrast$CdryColor = citadel_contrast$CdryDE = NA
citadel_contrast$ClayerRGB = citadel_contrast$ClayerColor = citadel_contrast$ClayerDE = NA
citadel_contrast$NocturnaRGB = citadel_contrast$NocturnaColor = citadel_contrast$NocturnaCode = citadel_contrast$NocturnaDE = NA
citadel_contrast$P3RGB = citadel_contrast$P3Color = citadel_contrast$P3Code = citadel_contrast$P3DE = NA
citadel_contrast$RbonesRGB = citadel_contrast$RbonesColor = citadel_contrast$RbonesCode = citadel_contrast$RbonesDE =NA
citadel_contrast$RcoreRGB = citadel_contrast$RcoreColor = citadel_contrast$RcoreCode = citadel_contrast$RcoreDE = NA
citadel_contrast$RpfinderRGB = citadel_contrast$RpfinderColor = citadel_contrast$RpfinderCode = citadel_contrast$RpfinderDE = NA
citadel_contrast$SfantasyRGB = citadel_contrast$SfantasyColor = citadel_contrast$SfantasyCode = citadel_contrast$SfantasyDE = NA
citadel_contrast$SscalecolRGB = citadel_contrast$SscalecolColor = citadel_contrast$SscalecolCode = citadel_contrast$SscalecolDE = NA
citadel_contrast$SwarfrontRGB = citadel_contrast$SwarfrontColor = citadel_contrast$SwarfrontCode = citadel_contrast$SwarfrontDE = NA
citadel_contrast$VfantasyRGB = citadel_contrast$VfantasyColor = citadel_contrast$VfantasyCode = citadel_contrast$VfantasyDE = NA
citadel_contrast$VgameRGB = citadel_contrast$VgameColor = citadel_contrast$VgameCode = citadel_contrast$VgameDE = NA
citadel_contrast$VmechaRGB = citadel_contrast$VmechaColor = citadel_contrast$VmechaCode = citadel_contrast$VmechaDE = NA
citadel_contrast$VmodelRGB = citadel_contrast$VmodelColor = citadel_contrast$VmodelCode = citadel_contrast$VmodelDE = NA

for(i in 1:dim(citadel_contrast)[1]){
  j_APnolzur = which.min(Cbase_APnolzur[i,])
  if(Ccontrast_APnolzur[i,j_APnolzur]<5){
    citadel_contrast$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; armypainter_nolzur$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    citadel_contrast$APnolzurDE[i] = Ccontrast_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(Ccontrast_APwarpaint[i,])[1]
  if(Ccontrast_APwarpaint[i,j_APwarpaint]<5){
    citadel_contrast$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; citadel_contrast$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; citadel_contrast$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    citadel_contrast$APwarpaintDE[i] = Ccontrast_APwarpaint[i,j_APwarpaint]
  }

  j_Cbase = which.min(Ccontrast_Cbase[i,])[1]
  if(Ccontrast_Cbase[i,j_Cbase]<5){
    citadel_contrast$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; citadel_contrast$CbaseColor[i] = citadel_base$Color[j_Cbase]
    citadel_contrast$CbaseDE[i] = Ccontrast_Cbase[i,j_Cbase]
  }

  # j_Ccontrast = which.min(Ccontrast_Ccontrast[i,])[1]
  # if(Ccontrast_Ccontrast[i,j_Ccontrast]<5){
  #   citadel_contrast$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; citadel_contrast$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; citadel_contrast$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; citadel_contrast$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
  #   citadel_contrast$CcontrastDE[i] = Ccontrast_Ccontrast[i,j_Ccontrast]
  # }

  j_Cdry = which.min(Ccontrast_Cdry[i,])[1]
  if(Ccontrast_Cdry[i,j_Cdry]<5){
    citadel_contrast$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; citadel_contrast$CdryColor[i] = citadel_dry$Color[j_Cdry]
    citadel_contrast$CdryDE[i] = Ccontrast_Cdry[i,j_Cdry]
  }

  j_Clayer = which.min(Ccontrast_Clayer[i,])[1]
  if(Ccontrast_Clayer[i,j_Clayer]<5){
    citadel_contrast$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; citadel_contrast$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    citadel_contrast$ClayerDE[i] = Ccontrast_Clayer[i,j_Clayer]
  }

  j_Nocturna = which.min(Ccontrast_Nocturna[i,])[1]
  if(Ccontrast_Nocturna[i,j_Nocturna]<5){
    citadel_contrast$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; citadel_contrast$NocturnaColor[i] = nocturna$Color[j_Nocturna]; citadel_contrast$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    citadel_contrast$NocturnaDE[i] = Ccontrast_Nocturna[i,j_Nocturna]
  }

  j_P3 = which.min(Ccontrast_P3[i,])[1]
  if(Ccontrast_P3[i,j_P3]<5){
    citadel_contrast$P3RGB[i] = p3$RGB[j_P3]; citadel_contrast$P3Color[i] = p3$Color[j_P3]; citadel_contrast$P3Code[i] = p3$Code[j_P3]
    citadel_contrast$P3DE[i] = Ccontrast_P3[i,j_P3]
  }

  j_Rbones = which.min(Ccontrast_Rbones[i,])[1]
  if(Ccontrast_Rbones[i,j_Rbones]<5){
    citadel_contrast$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; citadel_contrast$RbonesColor[i] = reaper_bones$Color[j_Rbones]; citadel_contrast$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    citadel_contrast$RbonesDE[i] = Ccontrast_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(Ccontrast_Rcore[i,])[1]
  if(Ccontrast_Rcore[i,j_Rcore]<5){
    citadel_contrast$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; citadel_contrast$RcoreColor[i] = reaper_core$Color[j_Rcore]; citadel_contrast$RcoreCode[i] = reaper_core$Code[j_Rcore]
    citadel_contrast$RcoreDE[i] = Ccontrast_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(Ccontrast_Rpfinder[i,])[1]
  if(Ccontrast_Rpfinder[i,j_Rpfinder]<5){
    citadel_contrast$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; citadel_contrast$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; citadel_contrast$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    citadel_contrast$RpfinderDE[i] = Ccontrast_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(Ccontrast_Sfantasy[i,])[1]
  if(Ccontrast_Sfantasy[i,j_Sfantasy]<5){
    citadel_contrast$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; citadel_contrast$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; citadel_contrast$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    citadel_contrast$SfantasyDE[i] = Ccontrast_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(Ccontrast_Sscalecol[i,])[1]
  if(Ccontrast_Sscalecol[i,j_Sscalecol]<5){
    citadel_contrast$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; citadel_contrast$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; citadel_contrast$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    citadel_contrast$SscalecolDE[i] = Ccontrast_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(Ccontrast_Swarfront[i,])[1]
  if(Ccontrast_Swarfront[i,j_Swarfront]<5){
    citadel_contrast$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; citadel_contrast$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; citadel_contrast$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    citadel_contrast$SwarfrontDE[i] = Ccontrast_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(Ccontrast_Vfantasy[i,])[1]
  if(Ccontrast_Vfantasy[i,j_Vfantasy]<5){
    citadel_contrast$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; citadel_contrast$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; citadel_contrast$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    citadel_contrast$VfantasyDE[i] = Ccontrast_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(Ccontrast_Vgame[i,])[1]
  if(Ccontrast_Vgame[i,j_Vgame]<5){
    citadel_contrast$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; citadel_contrast$VgameColor[i] = vallejo_game$Color[j_Vgame]; citadel_contrast$VgameCode[i] = vallejo_game$Code[j_Vgame]
    citadel_contrast$VgameDE[i] = Ccontrast_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(Ccontrast_Vmecha[i,])[1]
  if(Ccontrast_Vmecha[i,j_Vmecha]<5){
    citadel_contrast$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; citadel_contrast$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; citadel_contrast$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    citadel_contrast$VmechaDE[i] = Ccontrast_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(Ccontrast_Vmodel[i,])[1]
  if(Ccontrast_Vmodel[i,j_Vmodel]<5){
    citadel_contrast$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; citadel_contrast$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; citadel_contrast$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    citadel_contrast$VmodelDE[i] = Ccontrast_Vmodel[i,j_Vmodel]
  }
}

index = cbind(
  citadel_contrast$APnolzurDE,
  citadel_contrast$APwarpaintDE,
  citadel_contrast$CbaseDE,
  # citadel_contrast$CcontrastDE,
  citadel_contrast$CdryDE,
  citadel_contrast$ClayerDE,
  citadel_contrast$NocturnaDE,
  citadel_contrast$P3DE,
  citadel_contrast$RbonesDE,
  citadel_contrast$RcoreDE,
  citadel_contrast$RpfinderDE,
  citadel_contrast$SfantasyDE,
  citadel_contrast$SscalecolDE,
  citadel_contrast$SwarfrontDE,
  citadel_contrast$VfantasyDE,
  citadel_contrast$VgameDE,
  citadel_contrast$VmechaDE,
  citadel_contrast$VmodelDE
)
citadel_contrast$UniqueIndex = rowSums(5-index,na.rm = T)

write.table(citadel_contrast,"citadel_contrast.csv",sep=",",row.names = F,na = "")


## Citadel Dry ####

citadel_dry = as.data.frame(citadel_dry)

citadel_dry$APnolzurRGB = citadel_dry$APnolzurColor = citadel_dry$APnolzurDE = NA
citadel_dry$APwarpaintRGB = citadel_dry$APwarpaintColor = citadel_dry$APwarpaintCode = citadel_dry$APwarpaintDE = NA
citadel_dry$CbaseRGB = citadel_dry$CbaseColor = citadel_dry$CbaseDE = NA
citadel_dry$CcontrastRGBlow = citadel_dry$CcontrastRGB = citadel_dry$CcontrastRGBhigh = citadel_dry$CcontrastColor = citadel_dry$CcontrastDE = NA
# citadel_dry$CdryRGB = citadel_dry$CdryColor = citadel_dry$CdryDE = NA
citadel_dry$ClayerRGB = citadel_dry$ClayerColor = citadel_dry$ClayerDE = NA
citadel_dry$NocturnaRGB = citadel_dry$NocturnaColor = citadel_dry$NocturnaCode = citadel_dry$NocturnaDE = NA
citadel_dry$P3RGB = citadel_dry$P3Color = citadel_dry$P3Code = citadel_dry$P3DE = NA
citadel_dry$RbonesRGB = citadel_dry$RbonesColor = citadel_dry$RbonesCode = citadel_dry$RbonesDE =NA
citadel_dry$RcoreRGB = citadel_dry$RcoreColor = citadel_dry$RcoreCode = citadel_dry$RcoreDE = NA
citadel_dry$RpfinderRGB = citadel_dry$RpfinderColor = citadel_dry$RpfinderCode = citadel_dry$RpfinderDE = NA
citadel_dry$SfantasyRGB = citadel_dry$SfantasyColor = citadel_dry$SfantasyCode = citadel_dry$SfantasyDE = NA
citadel_dry$SscalecolRGB = citadel_dry$SscalecolColor = citadel_dry$SscalecolCode = citadel_dry$SscalecolDE = NA
citadel_dry$SwarfrontRGB = citadel_dry$SwarfrontColor = citadel_dry$SwarfrontCode = citadel_dry$SwarfrontDE = NA
citadel_dry$VfantasyRGB = citadel_dry$VfantasyColor = citadel_dry$VfantasyCode = citadel_dry$VfantasyDE = NA
citadel_dry$VgameRGB = citadel_dry$VgameColor = citadel_dry$VgameCode = citadel_dry$VgameDE = NA
citadel_dry$VmechaRGB = citadel_dry$VmechaColor = citadel_dry$VmechaCode = citadel_dry$VmechaDE = NA
citadel_dry$VmodelRGB = citadel_dry$VmodelColor = citadel_dry$VmodelCode = citadel_dry$VmodelDE = NA

for(i in 1:dim(citadel_dry)[1]){
  j_APnolzur = which.min(Cdry_APnolzur[i,])
  if(Cdry_APnolzur[i,j_APnolzur]<5){
    citadel_dry$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; citadel_dry$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    citadel_dry$APnolzurDE[i] = Cdry_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(Cdry_APwarpaint[i,])[1]
  if(Cdry_APwarpaint[i,j_APwarpaint]<5){
    citadel_dry$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; citadel_dry$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; citadel_dry$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    citadel_dry$APwarpaintDE[i] = Cdry_APwarpaint[i,j_APwarpaint]
  }

  j_Cbase = which.min(Cdry_Cbase[i,])[1]
  if(Cdry_Cbase[i,j_Cbase]<5){
    citadel_dry$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; citadel_dry$CbaseColor[i] = citadel_base$Color[j_Cbase]
    citadel_dry$CbaseDE[i] = Cdry_Cbase[i,j_Cbase]
  }

  j_Ccontrast = which.min(Cdry_Ccontrast[i,])[1]
  if(Cdry_Ccontrast[i,j_Ccontrast]<5){
    citadel_dry$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; citadel_dry$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; citadel_dry$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; citadel_dry$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    citadel_dry$CcontrastDE[i] = Cdry_Ccontrast[i,j_Ccontrast]
  }

  # j_Cdry = which.min(Cdry_Cdry[i,])[1]
  # if(Cdry_Cdry[i,j_Cdry]<5){
  #   citadel_dry$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; citadel_dry$CdryColor[i] = citadel_dry$Color[j_Cdry]; citadel_dry$CdryCode[i] = armypainter_warpaint$Code[j_Cdry]
  #   citadel_dry$CdryDE[i] = Cdry_Cdry[i,j_Cdry]
  # }

  j_Clayer = which.min(Cdry_Clayer[i,])[1]
  if(Cdry_Clayer[i,j_Clayer]<5){
    citadel_dry$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; citadel_dry$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    citadel_dry$ClayerDE[i] = Cdry_Clayer[i,j_Clayer]
  }

  j_Nocturna = which.min(Cdry_Nocturna[i,])[1]
  if(Cdry_Nocturna[i,j_Nocturna]<5){
    citadel_dry$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; citadel_dry$NocturnaColor[i] = nocturna$Color[j_Nocturna]; citadel_dry$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    citadel_dry$NocturnaDE[i] = Cdry_Nocturna[i,j_Nocturna]
  }

  j_P3 = which.min(Cdry_P3[i,])[1]
  if(Cdry_P3[i,j_P3]<5){
    citadel_dry$P3RGB[i] = p3$RGB[j_P3]; citadel_dry$P3Color[i] = p3$Color[j_P3]; citadel_dry$P3Code[i] = p3$Code[j_P3]
    citadel_dry$P3DE[i] = Cdry_P3[i,j_P3]
  }

  j_Rbones = which.min(Cdry_Rbones[i,])[1]
  if(Cdry_Rbones[i,j_Rbones]<5){
    citadel_dry$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; citadel_dry$RbonesColor[i] = reaper_bones$Color[j_Rbones]; citadel_dry$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    citadel_dry$RbonesDE[i] = Cdry_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(Cdry_Rcore[i,])[1]
  if(Cdry_Rcore[i,j_Rcore]<5){
    citadel_dry$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; citadel_dry$RcoreColor[i] = reaper_core$Color[j_Rcore]; citadel_dry$RcoreCode[i] = reaper_core$Code[j_Rcore]
    citadel_dry$RcoreDE[i] = Cdry_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(Cdry_Rpfinder[i,])[1]
  if(Cdry_Rpfinder[i,j_Rpfinder]<5){
    citadel_dry$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; citadel_dry$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; citadel_dry$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    citadel_dry$RpfinderDE[i] = Cdry_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(Cdry_Sfantasy[i,])[1]
  if(Cdry_Sfantasy[i,j_Sfantasy]<5){
    citadel_dry$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; citadel_dry$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; citadel_dry$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    citadel_dry$SfantasyDE[i] = Cdry_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(Cdry_Sscalecol[i,])[1]
  if(Cdry_Sscalecol[i,j_Sscalecol]<5){
    citadel_dry$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; citadel_dry$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; citadel_dry$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    citadel_dry$SscalecolDE[i] = Cdry_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(Cdry_Swarfront[i,])[1]
  if(Cdry_Swarfront[i,j_Swarfront]<5){
    citadel_dry$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; citadel_dry$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; citadel_dry$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    citadel_dry$SwarfrontDE[i] = Cdry_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(Cdry_Vfantasy[i,])[1]
  if(Cdry_Vfantasy[i,j_Vfantasy]<5){
    citadel_dry$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; citadel_dry$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; citadel_dry$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    citadel_dry$VfantasyDE[i] = Cdry_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(Cdry_Vgame[i,])[1]
  if(Cdry_Vgame[i,j_Vgame]<5){
    citadel_dry$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; citadel_dry$VgameColor[i] = vallejo_game$Color[j_Vgame]; citadel_dry$VgameCode[i] = vallejo_game$Code[j_Vgame]
    citadel_dry$VgameDE[i] = Cdry_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(Cdry_Vmecha[i,])[1]
  if(Cdry_Vmecha[i,j_Vmecha]<5){
    citadel_dry$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; citadel_dry$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; citadel_dry$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    citadel_dry$VmechaDE[i] = Cdry_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(Cdry_Vmodel[i,])[1]
  if(Cdry_Vmodel[i,j_Vmodel]<5){
    citadel_dry$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; citadel_dry$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; citadel_dry$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    citadel_dry$VmodelDE[i] = Cdry_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  citadel_dry$APnolzurDE,
  citadel_dry$APwarpaintDE,
  citadel_dry$CbaseDE,
  citadel_dry$CcontrastDE,
  # citadel_dry$CdryDE,
  citadel_dry$ClayerDE,
  citadel_dry$NocturnaDE,
  citadel_dry$P3DE,
  citadel_dry$RbonesDE,
  citadel_dry$RcoreDE,
  citadel_dry$RpfinderDE,
  citadel_dry$SfantasyDE,
  citadel_dry$SscalecolDE,
  citadel_dry$SwarfrontDE,
  citadel_dry$VfantasyDE,
  citadel_dry$VgameDE,
  citadel_dry$VmechaDE,
  citadel_dry$VmodelDE
)
citadel_dry$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(citadel_dry,"citadel_dry.csv",sep=",",row.names = F,na = "")


## Citadel Layer ####

citadel_layer = as.data.frame(citadel_layer)

citadel_layer$APnolzurRGB = citadel_layer$APnolzurColor = citadel_layer$APnolzurDE = NA
citadel_layer$APwarpaintRGB = citadel_layer$APwarpaintColor = citadel_layer$APwarpaintCode = citadel_layer$APwarpaintDE = NA
citadel_layer$CbaseRGB = citadel_layer$CbaseColor = citadel_layer$CbaseDE = NA
citadel_layer$CcontrastRGBlow = citadel_layer$CcontrastRGB = citadel_layer$CcontrastRGBhigh = citadel_layer$CcontrastColor = citadel_layer$CcontrastDE = NA
citadel_layer$CdryRGB = citadel_layer$CdryColor = citadel_layer$CdryDE = NA
# citadel_layer$ClayerRGB = citadel_layer$ClayerColor = citadel_layer$ClayerDE = NA
citadel_layer$NocturnaRGB = citadel_layer$NocturnaColor = citadel_layer$NocturnaCode = citadel_layer$NocturnaDE = NA
citadel_layer$P3RGB = citadel_layer$P3Color = citadel_layer$P3Code = citadel_layer$P3DE = NA
citadel_layer$RbonesRGB = citadel_layer$RbonesColor = citadel_layer$RbonesCode = citadel_layer$RbonesDE =NA
citadel_layer$RcoreRGB = citadel_layer$RcoreColor = citadel_layer$RcoreCode = citadel_layer$RcoreDE = NA
citadel_layer$RpfinderRGB = citadel_layer$RpfinderColor = citadel_layer$RpfinderCode = citadel_layer$RpfinderDE = NA
citadel_layer$SfantasyRGB = citadel_layer$SfantasyColor = citadel_layer$SfantasyCode = citadel_layer$SfantasyDE = NA
citadel_layer$SscalecolRGB = citadel_layer$SscalecolColor = citadel_layer$SscalecolCode = citadel_layer$SscalecolDE = NA
citadel_layer$SwarfrontRGB = citadel_layer$SwarfrontColor = citadel_layer$SwarfrontCode = citadel_layer$SwarfrontDE = NA
citadel_layer$VfantasyRGB = citadel_layer$VfantasyColor = citadel_layer$VfantasyCode = citadel_layer$VfantasyDE = NA
citadel_layer$VgameRGB = citadel_layer$VgameColor = citadel_layer$VgameCode = citadel_layer$VgameDE = NA
citadel_layer$VmechaRGB = citadel_layer$VmechaColor = citadel_layer$VmechaCode = citadel_layer$VmechaDE = NA
citadel_layer$VmodelRGB = citadel_layer$VmodelColor = citadel_layer$VmodelCode = citadel_layer$VmodelDE = NA

for(i in 1:dim(citadel_layer)[1]){
  j_APnolzur = which.min(Clayer_APnolzur[i,])
  if(Clayer_APnolzur[i,j_APnolzur]<5){
    citadel_layer$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; citadel_layer$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    citadel_layer$APnolzurDE[i] = Clayer_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(Clayer_APwarpaint[i,])[1]
  if(Clayer_APwarpaint[i,j_APwarpaint]<5){
    citadel_layer$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; citadel_layer$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; citadel_layer$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    citadel_layer$APwarpaintDE[i] = Clayer_APwarpaint[i,j_APwarpaint]
  }

  j_Cbase = which.min(Clayer_Cbase[i,])[1]
  if(Clayer_Cbase[i,j_Cbase]<5){
    citadel_layer$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; citadel_layer$CbaseColor[i] = citadel_base$Color[j_Cbase]
    citadel_layer$CbaseDE[i] = Clayer_Cbase[i,j_Cbase]
  }

  j_Ccontrast = which.min(Clayer_Ccontrast[i,])[1]
  if(Clayer_Ccontrast[i,j_Ccontrast]<5){
    citadel_layer$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; citadel_layer$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; citadel_layer$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; citadel_layer$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    citadel_layer$CcontrastDE[i] = Clayer_Ccontrast[i,j_Ccontrast]
  }

  j_Cdry = which.min(Clayer_Cdry[i,])[1]
  if(Clayer_Cdry[i,j_Cdry]<5){
    citadel_layer$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; citadel_layer$CdryColor[i] = citadel_dry$Color[j_Cdry]
    citadel_layer$CdryDE[i] = Clayer_Cdry[i,j_Cdry]
  }

  # j_Clayer = which.min(Clayer_Clayer[i,])[1]
  # if(Clayer_Clayer[i,j_Clayer]<5){
  #   citadel_layer$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; citadel_layer$ClayerColor[i] = citadel_layer$Color[j_Clayer]; citadel_layer$ClayerCode[i] = armypainter_warpaint$Code[j_Clayer]
  #   citadel_layer$ClayerDE[i] = Clayer_Clayer[i,j_Clayer]
  # }

  j_Nocturna = which.min(Clayer_Nocturna[i,])[1]
  if(Clayer_Nocturna[i,j_Nocturna]<5){
    citadel_layer$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; citadel_layer$NocturnaColor[i] = nocturna$Color[j_Nocturna]; citadel_layer$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    citadel_layer$NocturnaDE[i] = Clayer_Nocturna[i,j_Nocturna]
  }

  j_P3 = which.min(Clayer_P3[i,])[1]
  if(Clayer_P3[i,j_P3]<5){
    citadel_layer$P3RGB[i] = p3$RGB[j_P3]; citadel_layer$P3Color[i] = p3$Color[j_P3]; citadel_layer$P3Code[i] = p3$Code[j_P3]
    citadel_layer$P3DE[i] = Clayer_P3[i,j_P3]
  }

  j_Rbones = which.min(Clayer_Rbones[i,])[1]
  if(Clayer_Rbones[i,j_Rbones]<5){
    citadel_layer$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; citadel_layer$RbonesColor[i] = reaper_bones$Color[j_Rbones]; citadel_layer$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    citadel_layer$RbonesDE[i] = Clayer_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(Clayer_Rcore[i,])[1]
  if(Clayer_Rcore[i,j_Rcore]<5){
    citadel_layer$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; citadel_layer$RcoreColor[i] = reaper_core$Color[j_Rcore]; citadel_layer$RcoreCode[i] = reaper_core$Code[j_Rcore]
    citadel_layer$RcoreDE[i] = Clayer_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(Clayer_Rpfinder[i,])[1]
  if(Clayer_Rpfinder[i,j_Rpfinder]<5){
    citadel_layer$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; citadel_layer$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; citadel_layer$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    citadel_layer$RpfinderDE[i] = Clayer_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(Clayer_Sfantasy[i,])[1]
  if(Clayer_Sfantasy[i,j_Sfantasy]<5){
    citadel_layer$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; citadel_layer$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; citadel_layer$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    citadel_layer$SfantasyDE[i] = Clayer_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(Clayer_Sscalecol[i,])[1]
  if(Clayer_Sscalecol[i,j_Sscalecol]<5){
    citadel_layer$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; citadel_layer$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; citadel_layer$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    citadel_layer$SscalecolDE[i] = Clayer_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(Clayer_Swarfront[i,])[1]
  if(Clayer_Swarfront[i,j_Swarfront]<5){
    citadel_layer$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; citadel_layer$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; citadel_layer$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    citadel_layer$SwarfrontDE[i] = Clayer_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(Clayer_Vfantasy[i,])[1]
  if(Clayer_Vfantasy[i,j_Vfantasy]<5){
    citadel_layer$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; citadel_layer$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; citadel_layer$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    citadel_layer$VfantasyDE[i] = Clayer_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(Clayer_Vgame[i,])[1]
  if(Clayer_Vgame[i,j_Vgame]<5){
    citadel_layer$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; citadel_layer$VgameColor[i] = vallejo_game$Color[j_Vgame]; citadel_layer$VgameCode[i] = vallejo_game$Code[j_Vgame]
    citadel_layer$VgameDE[i] = Clayer_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(Clayer_Vmecha[i,])[1]
  if(Clayer_Vmecha[i,j_Vmecha]<5){
    citadel_layer$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; citadel_layer$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; citadel_layer$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    citadel_layer$VmechaDE[i] = Clayer_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(Clayer_Vmodel[i,])[1]
  if(Clayer_Vmodel[i,j_Vmodel]<5){
    citadel_layer$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; citadel_layer$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; citadel_layer$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    citadel_layer$VmodelDE[i] = Clayer_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  citadel_layer$APnolzurDE,
  citadel_layer$APwarpaintDE,
  citadel_layer$CbaseDE,
  citadel_layer$CcontrastDE,
  citadel_layer$CdryDE,
  # citadel_layer$ClayerDE,
  citadel_layer$NocturnaDE,
  citadel_layer$P3DE,
  citadel_layer$RbonesDE,
  citadel_layer$RcoreDE,
  citadel_layer$RpfinderDE,
  citadel_layer$SfantasyDE,
  citadel_layer$SscalecolDE,
  citadel_layer$SwarfrontDE,
  citadel_layer$VfantasyDE,
  citadel_layer$VgameDE,
  citadel_layer$VmechaDE,
  citadel_layer$VmodelDE
)
citadel_layer$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(citadel_layer,"citadel_layer.csv",sep=",",row.names = F,na = "")


## Nocturna ####

nocturna = as.data.frame(nocturna)

nocturna$APnolzurRGB = nocturna$APnolzurColor = nocturna$APnolzurDE = NA
nocturna$APwarpaintRGB = nocturna$APwarpaintColor = nocturna$APwarpaintCode = nocturna$APwarpaintDE = NA
nocturna$CbaseRGB = nocturna$CbaseColor = nocturna$CbaseDE = NA
nocturna$CcontrastRGBlow = nocturna$CcontrastRGB = nocturna$CcontrastRGBhigh = nocturna$CcontrastColor = nocturna$CcontrastDE = NA
nocturna$CdryRGB = nocturna$CdryColor = nocturna$CdryDE = NA
nocturna$ClayerRGB = nocturna$ClayerColor = nocturna$ClayerDE = NA
# nocturna$NocturnaRGB = nocturna$NocturnaColor = nocturna$NocturnaCode = nocturna$NocturnaDE = NA
nocturna$P3RGB = nocturna$P3Color = nocturna$P3Code = nocturna$P3DE = NA
nocturna$RbonesRGB = nocturna$RbonesColor = nocturna$RbonesCode = nocturna$RbonesDE =NA
nocturna$RcoreRGB = nocturna$RcoreColor = nocturna$RcoreCode = nocturna$RcoreDE = NA
nocturna$RpfinderRGB = nocturna$RpfinderColor = nocturna$RpfinderCode = nocturna$RpfinderDE = NA
nocturna$SfantasyRGB = nocturna$SfantasyColor = nocturna$SfantasyCode = nocturna$SfantasyDE = NA
nocturna$SscalecolRGB = nocturna$SscalecolColor = nocturna$SscalecolCode = nocturna$SscalecolDE = NA
nocturna$SwarfrontRGB = nocturna$SwarfrontColor = nocturna$SwarfrontCode = nocturna$SwarfrontDE = NA
nocturna$VfantasyRGB = nocturna$VfantasyColor = nocturna$VfantasyCode = nocturna$VfantasyDE = NA
nocturna$VgameRGB = nocturna$VgameColor = nocturna$VgameCode = nocturna$VgameDE = NA
nocturna$VmechaRGB = nocturna$VmechaColor = nocturna$VmechaCode = nocturna$VmechaDE = NA
nocturna$VmodelRGB = nocturna$VmodelColor = nocturna$VmodelCode = nocturna$VmodelDE = NA

for(i in 1:dim(nocturna)[1]){
  j_APnolzur = which.min(Nocturna_APnolzur[i,])
  if(Nocturna_APnolzur[i,j_APnolzur]<5){
    nocturna$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; nocturna$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    nocturna$APnolzurDE[i] = Nocturna_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(Nocturna_APwarpaint[i,])[1]
  if(Nocturna_APwarpaint[i,j_APwarpaint]<5){
    nocturna$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; nocturna$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; nocturna$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    nocturna$APwarpaintDE[i] = Nocturna_APwarpaint[i,j_APwarpaint]
  }

  j_Cbase = which.min(Nocturna_Cbase[i,])[1]
  if(Nocturna_Cbase[i,j_Cbase]<5){
    nocturna$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; nocturna$CbaseColor[i] = citadel_base$Color[j_Cbase]
    nocturna$CbaseDE[i] = Nocturna_Cbase[i,j_Cbase]
  }

  j_Ccontrast = which.min(Nocturna_Ccontrast[i,])[1]
  if(Nocturna_Ccontrast[i,j_Ccontrast]<5){
    nocturna$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; nocturna$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; nocturna$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; nocturna$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    nocturna$CcontrastDE[i] = Nocturna_Ccontrast[i,j_Ccontrast]
  }

  j_Cdry = which.min(Nocturna_Cdry[i,])[1]
  if(Nocturna_Cdry[i,j_Cdry]<5){
    nocturna$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; nocturna$CdryColor[i] = citadel_dry$Color[j_Cdry]
    nocturna$CdryDE[i] = Nocturna_Cdry[i,j_Cdry]
  }

  j_Clayer = which.min(Nocturna_Clayer[i,])[1]
  if(Nocturna_Clayer[i,j_Clayer]<5){
    nocturna$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; nocturna$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    nocturna$ClayerDE[i] = Nocturna_Clayer[i,j_Clayer]
  }

  # j_Nocturna = which.min(Nocturna_Nocturna[i,])[1]
  # if(Nocturna_Nocturna[i,j_Nocturna]<5){
  #   nocturna$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; nocturna$NocturnaColor[i] = nocturna$Color[j_Nocturna]; nocturna$NocturnaCode[i] = nocturna$Code[j_Nocturna]
  #   nocturna$NocturnaDE[i] = Nocturna_Nocturna[i,j_Nocturna]
  # }

  j_P3 = which.min(Nocturna_P3[i,])[1]
  if(Nocturna_P3[i,j_P3]<5){
    nocturna$P3RGB[i] = p3$RGB[j_P3]; nocturna$P3Color[i] = p3$Color[j_P3]; nocturna$P3Code[i] = p3$Code[j_P3]
    nocturna$P3DE[i] = Nocturna_P3[i,j_P3]
  }

  j_Rbones = which.min(Nocturna_Rbones[i,])[1]
  if(Nocturna_Rbones[i,j_Rbones]<5){
    nocturna$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; nocturna$RbonesColor[i] = reaper_bones$Color[j_Rbones]; nocturna$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    nocturna$RbonesDE[i] = Nocturna_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(Nocturna_Rcore[i,])[1]
  if(Nocturna_Rcore[i,j_Rcore]<5){
    nocturna$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; nocturna$RcoreColor[i] = reaper_core$Color[j_Rcore]; nocturna$RcoreCode[i] = reaper_core$Code[j_Rcore]
    nocturna$RcoreDE[i] = Nocturna_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(Nocturna_Rpfinder[i,])[1]
  if(Nocturna_Rpfinder[i,j_Rpfinder]<5){
    nocturna$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; nocturna$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; nocturna$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    nocturna$RpfinderDE[i] = Nocturna_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(Nocturna_Sfantasy[i,])[1]
  if(Nocturna_Sfantasy[i,j_Sfantasy]<5){
    nocturna$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; nocturna$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; nocturna$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    nocturna$SfantasyDE[i] = Nocturna_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(Nocturna_Sscalecol[i,])[1]
  if(Nocturna_Sscalecol[i,j_Sscalecol]<5){
    nocturna$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; nocturna$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; nocturna$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    nocturna$SscalecolDE[i] = Nocturna_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(Nocturna_Swarfront[i,])[1]
  if(Nocturna_Swarfront[i,j_Swarfront]<5){
    nocturna$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; nocturna$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; nocturna$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    nocturna$SwarfrontDE[i] = Nocturna_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(Nocturna_Vfantasy[i,])[1]
  if(Nocturna_Vfantasy[i,j_Vfantasy]<5){
    nocturna$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; nocturna$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; nocturna$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    nocturna$VfantasyDE[i] = Nocturna_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(Nocturna_Vgame[i,])[1]
  if(Nocturna_Vgame[i,j_Vgame]<5){
    nocturna$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; nocturna$VgameColor[i] = vallejo_game$Color[j_Vgame]; nocturna$VgameCode[i] = vallejo_game$Code[j_Vgame]
    nocturna$VgameDE[i] = Nocturna_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(Nocturna_Vmecha[i,])[1]
  if(Nocturna_Vmecha[i,j_Vmecha]<5){
    nocturna$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; nocturna$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; nocturna$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    nocturna$VmechaDE[i] = Nocturna_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(Nocturna_Vmodel[i,])[1]
  if(Nocturna_Vmodel[i,j_Vmodel]<5){
    nocturna$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; nocturna$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; nocturna$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    nocturna$VmodelDE[i] = Nocturna_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  nocturna$APnolzurDE,
  nocturna$APwarpaintDE,
  nocturna$CbaseDE,
  nocturna$CcontrastDE,
  nocturna$CdryDE,
  nocturna$ClayerDE,
  # nocturna$NocturnaDE,
  nocturna$P3DE,
  nocturna$RbonesDE,
  nocturna$RcoreDE,
  nocturna$RpfinderDE,
  nocturna$SfantasyDE,
  nocturna$SscalecolDE,
  nocturna$SwarfrontDE,
  nocturna$VfantasyDE,
  nocturna$VgameDE,
  nocturna$VmechaDE,
  nocturna$VmodelDE
)
nocturna$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(nocturna,"nocturna.csv",sep=",",row.names = F,na = "")


## P3 ####

p3 = as.data.frame(p3)

p3$APnolzurRGB = p3$APnolzurColor = p3$APnolzurDE = NA
p3$APwarpaintRGB = p3$APwarpaintColor = p3$APwarpaintCode = p3$APwarpaintDE = NA
p3$CbaseRGB = p3$CbaseColor = p3$CbaseDE = NA
p3$CcontrastRGBlow = p3$CcontrastRGB = p3$CcontrastRGBhigh = p3$CcontrastColor = p3$CcontrastDE = NA
p3$CdryRGB = p3$CdryColor = p3$CdryDE = NA
p3$ClayerRGB = p3$ClayerColor = p3$ClayerDE = NA
p3$NocturnaRGB = p3$NocturnaColor = p3$NocturnaCode = p3$NocturnaDE = NA
# p3$P3RGB = p3$P3Color = p3$P3Code = p3$P3DE = NA
p3$RbonesRGB = p3$RbonesColor = p3$RbonesCode = p3$RbonesDE =NA
p3$RcoreRGB = p3$RcoreColor = p3$RcoreCode = p3$RcoreDE = NA
p3$RpfinderRGB = p3$RpfinderColor = p3$RpfinderCode = p3$RpfinderDE = NA
p3$SfantasyRGB = p3$SfantasyColor = p3$SfantasyCode = p3$SfantasyDE = NA
p3$SscalecolRGB = p3$SscalecolColor = p3$SscalecolCode = p3$SscalecolDE = NA
p3$SwarfrontRGB = p3$SwarfrontColor = p3$SwarfrontCode = p3$SwarfrontDE = NA
p3$VfantasyRGB = p3$VfantasyColor = p3$VfantasyCode = p3$VfantasyDE = NA
p3$VgameRGB = p3$VgameColor = p3$VgameCode = p3$VgameDE = NA
p3$VmechaRGB = p3$VmechaColor = p3$VmechaCode = p3$VmechaDE = NA
p3$VmodelRGB = p3$VmodelColor = p3$VmodelCode = p3$VmodelDE = NA

for(i in 1:dim(p3)[1]){
  j_APnolzur = which.min(P3_APnolzur[i,])
  if(P3_APnolzur[i,j_APnolzur]<5){
    p3$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; p3$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    p3$APnolzurDE[i] = P3_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(P3_APwarpaint[i,])[1]
  if(P3_APwarpaint[i,j_APwarpaint]<5){
    p3$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; p3$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; p3$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    p3$APwarpaintDE[i] = P3_APwarpaint[i,j_APwarpaint]
  }

  j_Cbase = which.min(P3_Cbase[i,])[1]
  if(P3_Cbase[i,j_Cbase]<5){
    p3$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; p3$CbaseColor[i] = citadel_base$Color[j_Cbase]
    p3$CbaseDE[i] = P3_Cbase[i,j_Cbase]
  }

  j_Ccontrast = which.min(P3_Ccontrast[i,])[1]
  if(P3_Ccontrast[i,j_Ccontrast]<5){
    p3$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; p3$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; p3$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; p3$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    p3$CcontrastDE[i] = P3_Ccontrast[i,j_Ccontrast]
  }

  j_Cdry = which.min(P3_Cdry[i,])[1]
  if(P3_Cdry[i,j_Cdry]<5){
    p3$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; p3$CdryColor[i] = citadel_dry$Color[j_Cdry]
    p3$CdryDE[i] = P3_Cdry[i,j_Cdry]
  }

  j_Clayer = which.min(P3_Clayer[i,])[1]
  if(P3_Clayer[i,j_Clayer]<5){
    p3$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; p3$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    p3$ClayerDE[i] = P3_Clayer[i,j_Clayer]
  }

  j_Nocturna = which.min(P3_Nocturna[i,])[1]
  if(P3_Nocturna[i,j_Nocturna]<5){
    p3$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; p3$NocturnaColor[i] = nocturna$Color[j_Nocturna]; p3$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    p3$NocturnaDE[i] = P3_Nocturna[i,j_Nocturna]
  }

  # j_P3 = which.min(P3_P3[i,])[1]
  # if(P3_P3[i,j_P3]<5){
  #   p3$P3RGB[i] = p3$RGB[j_P3]; p3$P3Color[i] = p3$Color[j_P3]; p3$P3Code[i] = p3$Code[j_P3]
  #   p3$P3DE[i] = P3_P3[i,j_P3]
  # }

  j_Rbones = which.min(P3_Rbones[i,])[1]
  if(P3_Rbones[i,j_Rbones]<5){
    p3$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; p3$RbonesColor[i] = reaper_bones$Color[j_Rbones]; p3$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    p3$RbonesDE[i] = P3_Rbones[i,j_Rbones]
  }

  j_Rcore = which.min(P3_Rcore[i,])[1]
  if(P3_Rcore[i,j_Rcore]<5){
    p3$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; p3$RcoreColor[i] = reaper_core$Color[j_Rcore]; p3$RcoreCode[i] = reaper_core$Code[j_Rcore]
    p3$RcoreDE[i] = P3_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(P3_Rpfinder[i,])[1]
  if(P3_Rpfinder[i,j_Rpfinder]<5){
    p3$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; p3$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; p3$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    p3$RpfinderDE[i] = P3_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(P3_Sfantasy[i,])[1]
  if(P3_Sfantasy[i,j_Sfantasy]<5){
    p3$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; p3$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; p3$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    p3$SfantasyDE[i] = P3_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(P3_Sscalecol[i,])[1]
  if(P3_Sscalecol[i,j_Sscalecol]<5){
    p3$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; p3$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; p3$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    p3$SscalecolDE[i] = P3_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(P3_Swarfront[i,])[1]
  if(P3_Swarfront[i,j_Swarfront]<5){
    p3$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; p3$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; p3$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    p3$SwarfrontDE[i] = P3_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(P3_Vfantasy[i,])[1]
  if(P3_Vfantasy[i,j_Vfantasy]<5){
    p3$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; p3$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; p3$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    p3$VfantasyDE[i] = P3_Vfantasy[i,j_Vfantasy]
  }

  j_Vgame = which.min(P3_Vgame[i,])[1]
  if(P3_Vgame[i,j_Vgame]<5){
    p3$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; p3$VgameColor[i] = vallejo_game$Color[j_Vgame]; p3$VgameCode[i] = vallejo_game$Code[j_Vgame]
    p3$VgameDE[i] = P3_Vgame[i,j_Vgame]
  }

  j_Vmecha = which.min(P3_Vmecha[i,])[1]
  if(P3_Vmecha[i,j_Vmecha]<5){
    p3$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; p3$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; p3$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    p3$VmechaDE[i] = P3_Vmecha[i,j_Vmecha]
  }

  j_Vmodel = which.min(P3_Vmodel[i,])[1]
  if(P3_Vmodel[i,j_Vmodel]<5){
    p3$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; p3$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; p3$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    p3$VmodelDE[i] = P3_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  p3$APnolzurDE,
  p3$APwarpaintDE,
  p3$CbaseDE,
  p3$CcontrastDE,
  p3$CdryDE,
  p3$ClayerDE,
  p3$NocturnaDE,
  # p3$P3DE,
  p3$RbonesDE,
  p3$RcoreDE,
  p3$RpfinderDE,
  p3$SfantasyDE,
  p3$SscalecolDE,
  p3$SwarfrontDE,
  p3$VfantasyDE,
  p3$VgameDE,
  p3$VmechaDE,
  p3$VmodelDE
)
p3$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(p3,"p3.csv",sep=",",row.names = F,na = "")


## Reaper Bones ####

reaper_bones = as.data.frame(reaper_bones)

 reaper_bones$APnolzurRGB = reaper_bones$APnolzurColor = reaper_bones$APnolzurDE = NA
reaper_bones$APwarpaintRGB = reaper_bones$APwarpaintColor = reaper_bones$APwarpaintCode = reaper_bones$APwarpaintDE = NA
reaper_bones$CbaseRGB = reaper_bones$CbaseColor = reaper_bones$CbaseDE = NA
reaper_bones$CcontrastRGBlow = reaper_bones$CcontrastRGB = reaper_bones$CcontrastRGBhigh = reaper_bones$CcontrastColor = reaper_bones$CcontrastDE = NA
reaper_bones$CdryRGB = reaper_bones$CdryColor = reaper_bones$CdryDE = NA
reaper_bones$ClayerRGB = reaper_bones$ClayerColor = reaper_bones$ClayerDE = NA
reaper_bones$NocturnaRGB = reaper_bones$NocturnaColor = reaper_bones$NocturnaCode = reaper_bones$NocturnaDE = NA
reaper_bones$P3RGB = reaper_bones$P3Color = reaper_bones$P3Code = reaper_bones$P3DE = NA
# reaper_bones$RbonesRGB = reaper_bones$RbonesColor = reaper_bones$RbonesCode = reaper_bones$RbonesDE =NA
reaper_bones$RcoreRGB = reaper_bones$RcoreColor = reaper_bones$RcoreCode = reaper_bones$RcoreDE = NA
reaper_bones$RpfinderRGB = reaper_bones$RpfinderColor = reaper_bones$RpfinderCode = reaper_bones$RpfinderDE = NA
reaper_bones$SfantasyRGB = reaper_bones$SfantasyColor = reaper_bones$SfantasyCode = reaper_bones$SfantasyDE = NA
reaper_bones$SscalecolRGB = reaper_bones$SscalecolColor = reaper_bones$SscalecolCode = reaper_bones$SscalecolDE = NA
reaper_bones$SwarfrontRGB = reaper_bones$SwarfrontColor = reaper_bones$SwarfrontCode = reaper_bones$SwarfrontDE = NA
reaper_bones$VfantasyRGB = reaper_bones$VfantasyColor = reaper_bones$VfantasyCode = reaper_bones$VfantasyDE = NA
reaper_bones$VgameRGB = reaper_bones$VgameColor = reaper_bones$VgameCode = reaper_bones$VgameDE = NA
reaper_bones$VmechaRGB = reaper_bones$VmechaColor = reaper_bones$VmechaCode = reaper_bones$VmechaDE = NA
reaper_bones$VmodelRGB = reaper_bones$VmodelColor = reaper_bones$VmodelCode = reaper_bones$VmodelDE = NA

for(i in 1:dim(reaper_bones)[1]){
  j_APnolzur = which.min(Rbones_APnolzur[i,])
  if(Rbones_APnolzur[i,j_APnolzur]<5){
    reaper_bones$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; reaper_bones$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    reaper_bones$APnolzurDE[i] = Rbones_APnolzur[i,j_APnolzur]
  }

  j_APwarpaint = which.min(Rbones_APwarpaint[i,])[1]
  if(Rbones_APwarpaint[i,j_APwarpaint]<5){
    reaper_bones$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; reaper_bones$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; reaper_bones$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    reaper_bones$APwarpaintDE[i] = Rbones_APwarpaint[i,j_APwarpaint]
  }

  j_Cbase = which.min(Rbones_Cbase[i,])[1]
  if(Rbones_Cbase[i,j_Cbase]<5){
    reaper_bones$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; reaper_bones$CbaseColor[i] = citadel_base$Color[j_Cbase]
    reaper_bones$CbaseDE[i] = Rbones_Cbase[i,j_Cbase]
  }

  j_Ccontrast = which.min(Rbones_Ccontrast[i,])[1]
  if(Rbones_Ccontrast[i,j_Ccontrast]<5){
    reaper_bones$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; reaper_bones$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; reaper_bones$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; reaper_bones$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    reaper_bones$CcontrastDE[i] = Rbones_Ccontrast[i,j_Ccontrast]
  }

  j_Cdry = which.min(Rbones_Cdry[i,])[1]
  if(Rbones_Cdry[i,j_Cdry]<5){
    reaper_bones$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; reaper_bones$CdryColor[i] = citadel_dry$Color[j_Cdry]
    reaper_bones$CdryDE[i] = Rbones_Cdry[i,j_Cdry]
  }

  j_Clayer = which.min(Rbones_Clayer[i,])[1]
  if(Rbones_Clayer[i,j_Clayer]<5){
    reaper_bones$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; reaper_bones$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    reaper_bones$ClayerDE[i] = Rbones_Clayer[i,j_Clayer]
  }

  j_Nocturna = which.min(Rbones_Nocturna[i,])[1]
  if(Rbones_Nocturna[i,j_Nocturna]<5){
    reaper_bones$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; reaper_bones$NocturnaColor[i] = nocturna$Color[j_Nocturna]; reaper_bones$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    reaper_bones$NocturnaDE[i] = Rbones_Nocturna[i,j_Nocturna]
  }

  j_P3 = which.min(Rbones_P3[i,])[1]
  if(Rbones_P3[i,j_P3]<5){
    reaper_bones$P3RGB[i] = p3$RGB[j_P3]; reaper_bones$P3Color[i] = p3$Color[j_P3]; reaper_bones$P3Code[i] = p3$Code[j_P3]
    reaper_bones$P3DE[i] = Rbones_P3[i,j_P3]
  }

  # j_Rbones = which.min(Rbones_Rbones[i,])[1]
  # if(Rbones_Rbones[i,j_Rbones]<5){
  #   reaper_bones$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; reaper_bones$RbonesColor[i] = reaper_bones$Color[j_Rbones]; reaper_bones$RbonesCode[i] = reaper_bones$Code[j_Rbones]
  #   reaper_bones$RbonesDE[i] = Rbones_Rbones[i,j_Rbones]
  # }

  j_Rcore = which.min(Rbones_Rcore[i,])[1]
  if(Rbones_Rcore[i,j_Rcore]<5){
    reaper_bones$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; reaper_bones$RcoreColor[i] = reaper_core$Color[j_Rcore]; reaper_bones$RcoreCode[i] = reaper_core$Code[j_Rcore]
    reaper_bones$RcoreDE[i] = Rbones_Rcore[i,j_Rcore]
  }

  j_Rpfinder = which.min(Rbones_Rpfinder[i,])[1]
  if(Rbones_Rpfinder[i,j_Rpfinder]<5){
    reaper_bones$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; reaper_bones$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; reaper_bones$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    reaper_bones$RpfinderDE[i] = Rbones_Rpfinder[i,j_Rpfinder]
  }

  j_Sfantasy = which.min(Rbones_Sfantasy[i,])[1]
  if(Rbones_Sfantasy[i,j_Sfantasy]<5){
    reaper_bones$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; reaper_bones$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; reaper_bones$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    reaper_bones$SfantasyDE[i] = Rbones_Sfantasy[i,j_Sfantasy]
  }

  j_Sscalecol = which.min(Rbones_Sscalecol[i,])[1]
  if(Rbones_Sscalecol[i,j_Sscalecol]<5){
    reaper_bones$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; reaper_bones$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; reaper_bones$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    reaper_bones$SscalecolDE[i] = Rbones_Sscalecol[i,j_Sscalecol]
  }

  j_Swarfront = which.min(Rbones_Swarfront[i,])[1]
  if(Rbones_Swarfront[i,j_Swarfront]<5){
    reaper_bones$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; reaper_bones$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; reaper_bones$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    reaper_bones$SwarfrontDE[i] = Rbones_Swarfront[i,j_Swarfront]
  }

  j_Vfantasy = which.min(Rbones_Vfantasy[i,])[1]
  if(Rbones_Vfantasy[i,j_Vfantasy]<5){
    reaper_bones$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; reaper_bones$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; reaper_bones$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    reaper_bones$VfantasyDE[i] = Rbones_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Rbones_Vgame[i,])[1]
  if(Rbones_Vgame[i,j_Vgame]<5){
    reaper_bones$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; reaper_bones$VgameColor[i] = vallejo_game$Color[j_Vgame]; reaper_bones$VgameCode[i] = vallejo_game$Code[j_Vgame]
    reaper_bones$VgameDE[i] = Rbones_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Rbones_Vmecha[i,])[1]
  if(Rbones_Vmecha[i,j_Vmecha]<5){
    reaper_bones$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; reaper_bones$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; reaper_bones$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    reaper_bones$VmechaDE[i] = Rbones_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Rbones_Vmodel[i,])[1]
  if(Rbones_Vmodel[i,j_Vmodel]<5){
    reaper_bones$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; reaper_bones$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; reaper_bones$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    reaper_bones$VmodelDE[i] = Rbones_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  reaper_bones$APnolzurDE,
  reaper_bones$APwarpaintDE,
  reaper_bones$CbaseDE,
  reaper_bones$CcontrastDE,
  reaper_bones$CdryDE,
  reaper_bones$ClayerDE,
  reaper_bones$NocturnaDE,
  reaper_bones$P3DE,
  # reaper_bones$RbonesDE,
  reaper_bones$RcoreDE,
  reaper_bones$RpfinderDE,
  reaper_bones$SfantasyDE,
  reaper_bones$SscalecolDE,
  reaper_bones$SwarfrontDE,
  reaper_bones$VfantasyDE,
  reaper_bones$VgameDE,
  reaper_bones$VmechaDE,
  reaper_bones$VmodelDE
)
reaper_bones$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(reaper_bones,"reaper_bones.csv",sep=",",row.names = F,na = "")


## Reaper Core ####

reaper_core = as.data.frame(reaper_core)

reaper_core$APnolzurRGB = reaper_core$APnolzurColor = reaper_core$APnolzurDE = NA
reaper_core$APwarpaintRGB = reaper_core$APwarpaintColor = reaper_core$APwarpaintCode = reaper_core$APwarpaintDE = NA
reaper_core$CbaseRGB = reaper_core$CbaseColor = reaper_core$CbaseDE = NA
reaper_core$CcontrastRGBlow = reaper_core$CcontrastRGB = reaper_core$CcontrastRGBhigh = reaper_core$CcontrastColor = reaper_core$CcontrastDE = NA
reaper_core$CdryRGB = reaper_core$CdryColor = reaper_core$CdryDE = NA
reaper_core$ClayerRGB = reaper_core$ClayerColor = reaper_core$ClayerDE = NA
reaper_core$NocturnaRGB = reaper_core$NocturnaColor = reaper_core$NocturnaCode = reaper_core$NocturnaDE = NA
reaper_core$P3RGB = reaper_core$P3Color = reaper_core$P3Code = reaper_core$P3DE = NA
reaper_core$RbonesRGB = reaper_core$RbonesColor = reaper_core$RbonesCode = reaper_core$RbonesDE =NA
# reaper_core$RcoreRGB = reaper_core$RcoreColor = reaper_core$RcoreCode = reaper_core$RcoreDE = NA
reaper_core$RpfinderRGB = reaper_core$RpfinderColor = reaper_core$RpfinderCode = reaper_core$RpfinderDE = NA
reaper_core$SfantasyRGB = reaper_core$SfantasyColor = reaper_core$SfantasyCode = reaper_core$SfantasyDE = NA
reaper_core$SscalecolRGB = reaper_core$SscalecolColor = reaper_core$SscalecolCode = reaper_core$SscalecolDE = NA
reaper_core$SwarfrontRGB = reaper_core$SwarfrontColor = reaper_core$SwarfrontCode = reaper_core$SwarfrontDE = NA
reaper_core$VfantasyRGB = reaper_core$VfantasyColor = reaper_core$VfantasyCode = reaper_core$VfantasyDE = NA
reaper_core$VgameRGB = reaper_core$VgameColor = reaper_core$VgameCode = reaper_core$VgameDE = NA
reaper_core$VmechaRGB = reaper_core$VmechaColor = reaper_core$VmechaCode = reaper_core$VmechaDE = NA
reaper_core$VmodelRGB = reaper_core$VmodelColor = reaper_core$VmodelCode = reaper_core$VmodelDE = NA

for(i in 1:dim(reaper_core)[1]){
  j_APnolzur = which.min(Rcore_APnolzur[i,])
  if(Rcore_APnolzur[i,j_APnolzur]<5){
    reaper_core$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; reaper_core$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    reaper_core$APnolzurDE[i] = Rcore_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Rcore_APwarpaint[i,])[1]
  if(Rcore_APwarpaint[i,j_APwarpaint]<5){
    reaper_core$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; reaper_core$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; reaper_core$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    reaper_core$APwarpaintDE[i] = Rcore_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Rcore_Cbase[i,])[1]
  if(Rcore_Cbase[i,j_Cbase]<5){
    reaper_core$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; reaper_core$CbaseColor[i] = citadel_base$Color[j_Cbase]
    reaper_core$CbaseDE[i] = Rcore_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Rcore_Ccontrast[i,])[1]
  if(Rcore_Ccontrast[i,j_Ccontrast]<5){
    reaper_core$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; reaper_core$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; reaper_core$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; reaper_core$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    reaper_core$CcontrastDE[i] = Rcore_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Rcore_Cdry[i,])[1]
  if(Rcore_Cdry[i,j_Cdry]<5){
    reaper_core$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; reaper_core$CdryColor[i] = citadel_dry$Color[j_Cdry]
    reaper_core$CdryDE[i] = Rcore_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Rcore_Clayer[i,])[1]
  if(Rcore_Clayer[i,j_Clayer]<5){
    reaper_core$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; reaper_core$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    reaper_core$ClayerDE[i] = Rcore_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Rcore_Nocturna[i,])[1]
  if(Rcore_Nocturna[i,j_Nocturna]<5){
    reaper_core$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; reaper_core$NocturnaColor[i] = nocturna$Color[j_Nocturna]; reaper_core$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    reaper_core$NocturnaDE[i] = Rcore_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Rcore_P3[i,])[1]
  if(Rcore_P3[i,j_P3]<5){
    reaper_core$P3RGB[i] = p3$RGB[j_P3]; reaper_core$P3Color[i] = p3$Color[j_P3]; reaper_core$P3Code[i] = p3$Code[j_P3]
    reaper_core$P3DE[i] = Rcore_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Rcore_Rbones[i,])[1]
  if(Rcore_Rbones[i,j_Rbones]<5){
    reaper_core$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; reaper_core$RbonesColor[i] = reaper_bones$Color[j_Rbones]; reaper_core$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    reaper_core$RbonesDE[i] = Rcore_Rbones[i,j_Rbones]
  }
  
  # j_Rcore = which.min(Rcore_Rcore[i,])[1]
  # if(Rcore_Rcore[i,j_Rcore]<5){
  #   reaper_core$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; reaper_core$RcoreColor[i] = reaper_core$Color[j_Rcore]; reaper_core$RcoreCode[i] = reaper_core$Code[j_Rcore]
  #   reaper_core$RcoreDE[i] = Rcore_Rcore[i,j_Rcore]
  # }
  
  j_Rpfinder = which.min(Rcore_Rpfinder[i,])[1]
  if(Rcore_Rpfinder[i,j_Rpfinder]<5){
    reaper_core$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; reaper_core$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; reaper_core$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    reaper_core$RpfinderDE[i] = Rcore_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Rcore_Sfantasy[i,])[1]
  if(Rcore_Sfantasy[i,j_Sfantasy]<5){
    reaper_core$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; reaper_core$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; reaper_core$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    reaper_core$SfantasyDE[i] = Rcore_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Rcore_Sscalecol[i,])[1]
  if(Rcore_Sscalecol[i,j_Sscalecol]<5){
    reaper_core$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; reaper_core$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; reaper_core$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    reaper_core$SscalecolDE[i] = Rcore_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Rcore_Swarfront[i,])[1]
  if(Rcore_Swarfront[i,j_Swarfront]<5){
    reaper_core$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; reaper_core$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; reaper_core$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    reaper_core$SwarfrontDE[i] = Rcore_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Rcore_Vfantasy[i,])[1]
  if(Rcore_Vfantasy[i,j_Vfantasy]<5){
    reaper_core$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; reaper_core$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; reaper_core$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    reaper_core$VfantasyDE[i] = Rcore_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Rcore_Vgame[i,])[1]
  if(Rcore_Vgame[i,j_Vgame]<5){
    reaper_core$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; reaper_core$VgameColor[i] = vallejo_game$Color[j_Vgame]; reaper_core$VgameCode[i] = vallejo_game$Code[j_Vgame]
    reaper_core$VgameDE[i] = Rcore_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Rcore_Vmecha[i,])[1]
  if(Rcore_Vmecha[i,j_Vmecha]<5){
    reaper_core$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; reaper_core$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; reaper_core$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    reaper_core$VmechaDE[i] = Rcore_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Rcore_Vmodel[i,])[1]
  if(Rcore_Vmodel[i,j_Vmodel]<5){
    reaper_core$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; reaper_core$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; reaper_core$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    reaper_core$VmodelDE[i] = Rcore_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  reaper_core$APnolzurDE,
  reaper_core$APwarpaintDE,
  reaper_core$CbaseDE,
  reaper_core$CcontrastDE,
  reaper_core$CdryDE,
  reaper_core$ClayerDE,
  reaper_core$NocturnaDE,
  reaper_core$P3DE,
  reaper_core$RbonesDE,
  # reaper_core$RcoreDE,
  reaper_core$RpfinderDE,
  reaper_core$SfantasyDE,
  reaper_core$SscalecolDE,
  reaper_core$SwarfrontDE,
  reaper_core$VfantasyDE,
  reaper_core$VgameDE,
  reaper_core$VmechaDE,
  reaper_core$VmodelDE
)
reaper_core$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(reaper_core,"reaper_core.csv",sep=",",row.names = F,na = "")


## Reaper Pathfinder ####

reaper_pathfinder = as.data.frame(reaper_pathfinder)

reaper_pathfinder$APnolzurRGB = reaper_pathfinder$APnolzurColor = reaper_pathfinder$APnolzurDE = NA
reaper_pathfinder$APwarpaintRGB = reaper_pathfinder$APwarpaintColor = reaper_pathfinder$APwarpaintCode = reaper_pathfinder$APwarpaintDE = NA
reaper_pathfinder$CbaseRGB = reaper_pathfinder$CbaseColor = reaper_pathfinder$CbaseDE = NA
reaper_pathfinder$CcontrastRGBlow = reaper_pathfinder$CcontrastRGB = reaper_pathfinder$CcontrastRGBhigh = reaper_pathfinder$CcontrastColor = reaper_pathfinder$CcontrastDE = NA
reaper_pathfinder$CdryRGB = reaper_pathfinder$CdryColor = reaper_pathfinder$CdryDE = NA
reaper_pathfinder$ClayerRGB = reaper_pathfinder$ClayerColor = reaper_pathfinder$ClayerDE = NA
reaper_pathfinder$NocturnaRGB = reaper_pathfinder$NocturnaColor = reaper_pathfinder$NocturnaCode = reaper_pathfinder$NocturnaDE = NA
reaper_pathfinder$P3RGB = reaper_pathfinder$P3Color = reaper_pathfinder$P3Code = reaper_pathfinder$P3DE = NA
reaper_pathfinder$RbonesRGB = reaper_pathfinder$RbonesColor = reaper_pathfinder$RbonesCode = reaper_pathfinder$RbonesDE =NA
reaper_pathfinder$RcoreRGB = reaper_pathfinder$RcoreColor = reaper_pathfinder$RcoreCode = reaper_pathfinder$RcoreDE = NA
# reaper_pathfinder$RpfinderRGB = reaper_pathfinder$RpfinderColor = reaper_pathfinder$RpfinderCode = reaper_pathfinder$RpfinderDE = NA
reaper_pathfinder$SfantasyRGB = reaper_pathfinder$SfantasyColor = reaper_pathfinder$SfantasyCode = reaper_pathfinder$SfantasyDE = NA
reaper_pathfinder$SscalecolRGB = reaper_pathfinder$SscalecolColor = reaper_pathfinder$SscalecolCode = reaper_pathfinder$SscalecolDE = NA
reaper_pathfinder$SwarfrontRGB = reaper_pathfinder$SwarfrontColor = reaper_pathfinder$SwarfrontCode = reaper_pathfinder$SwarfrontDE = NA
reaper_pathfinder$VfantasyRGB = reaper_pathfinder$VfantasyColor = reaper_pathfinder$VfantasyCode = reaper_pathfinder$VfantasyDE = NA
reaper_pathfinder$VgameRGB = reaper_pathfinder$VgameColor = reaper_pathfinder$VgameCode = reaper_pathfinder$VgameDE = NA
reaper_pathfinder$VmechaRGB = reaper_pathfinder$VmechaColor = reaper_pathfinder$VmechaCode = reaper_pathfinder$VmechaDE = NA
reaper_pathfinder$VmodelRGB = reaper_pathfinder$VmodelColor = reaper_pathfinder$VmodelCode = reaper_pathfinder$VmodelDE = NA

for(i in 1:dim(reaper_pathfinder)[1]){
  j_APnolzur = which.min(Rpfinder_APnolzur[i,])
  if(Rpfinder_APnolzur[i,j_APnolzur]<5){
    reaper_pathfinder$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; reaper_pathfinder$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    reaper_pathfinder$APnolzurDE[i] = Rpfinder_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Rpfinder_APwarpaint[i,])[1]
  if(Rpfinder_APwarpaint[i,j_APwarpaint]<5){
    reaper_pathfinder$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; reaper_pathfinder$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; reaper_pathfinder$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    reaper_pathfinder$APwarpaintDE[i] = Rpfinder_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Rpfinder_Cbase[i,])[1]
  if(Rpfinder_Cbase[i,j_Cbase]<5){
    reaper_pathfinder$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; reaper_pathfinder$CbaseColor[i] = citadel_base$Color[j_Cbase]
    reaper_pathfinder$CbaseDE[i] = Rpfinder_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Rpfinder_Ccontrast[i,])[1]
  if(Rpfinder_Ccontrast[i,j_Ccontrast]<5){
    reaper_pathfinder$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; reaper_pathfinder$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; reaper_pathfinder$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; reaper_pathfinder$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    reaper_pathfinder$CcontrastDE[i] = Rpfinder_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Rpfinder_Cdry[i,])[1]
  if(Rpfinder_Cdry[i,j_Cdry]<5){
    reaper_pathfinder$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; reaper_pathfinder$CdryColor[i] = citadel_dry$Color[j_Cdry]
    reaper_pathfinder$CdryDE[i] = Rpfinder_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Rpfinder_Clayer[i,])[1]
  if(Rpfinder_Clayer[i,j_Clayer]<5){
    reaper_pathfinder$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; reaper_pathfinder$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    reaper_pathfinder$ClayerDE[i] = Rpfinder_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Rpfinder_Nocturna[i,])[1]
  if(Rpfinder_Nocturna[i,j_Nocturna]<5){
    reaper_pathfinder$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; reaper_pathfinder$NocturnaColor[i] = nocturna$Color[j_Nocturna]; reaper_pathfinder$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    reaper_pathfinder$NocturnaDE[i] = Rpfinder_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Rpfinder_P3[i,])[1]
  if(Rpfinder_P3[i,j_P3]<5){
    reaper_pathfinder$P3RGB[i] = p3$RGB[j_P3]; reaper_pathfinder$P3Color[i] = p3$Color[j_P3]; reaper_pathfinder$P3Code[i] = p3$Code[j_P3]
    reaper_pathfinder$P3DE[i] = Rpfinder_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Rpfinder_Rbones[i,])[1]
  if(Rpfinder_Rbones[i,j_Rbones]<5){
    reaper_pathfinder$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; reaper_pathfinder$RbonesColor[i] = reaper_bones$Color[j_Rbones]; reaper_pathfinder$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    reaper_pathfinder$RbonesDE[i] = Rpfinder_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Rpfinder_Rcore[i,])[1]
  if(Rpfinder_Rcore[i,j_Rcore]<5){
    reaper_pathfinder$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; reaper_pathfinder$RcoreColor[i] = reaper_core$Color[j_Rcore]; reaper_pathfinder$RcoreCode[i] = reaper_core$Code[j_Rcore]
    reaper_pathfinder$RcoreDE[i] = Rpfinder_Rcore[i,j_Rcore]
  }
  
  # j_Rpfinder = which.min(Rpfinder_Rpfinder[i,])[1]
  # if(Rpfinder_Rpfinder[i,j_Rpfinder]<5){
  #   reaper_pathfinder$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; reaper_pathfinder$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; reaper_pathfinder$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
  #   reaper_pathfinder$RpfinderDE[i] = Rpfinder_Rpfinder[i,j_Rpfinder]
  # }
  
  j_Sfantasy = which.min(Rpfinder_Sfantasy[i,])[1]
  if(Rpfinder_Sfantasy[i,j_Sfantasy]<5){
    reaper_pathfinder$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; reaper_pathfinder$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; reaper_pathfinder$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    reaper_pathfinder$SfantasyDE[i] = Rpfinder_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Rpfinder_Sscalecol[i,])[1]
  if(Rpfinder_Sscalecol[i,j_Sscalecol]<5){
    reaper_pathfinder$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; reaper_pathfinder$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; reaper_pathfinder$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    reaper_pathfinder$SscalecolDE[i] = Rpfinder_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Rpfinder_Swarfront[i,])[1]
  if(Rpfinder_Swarfront[i,j_Swarfront]<5){
    reaper_pathfinder$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; reaper_pathfinder$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; reaper_pathfinder$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    reaper_pathfinder$SwarfrontDE[i] = Rpfinder_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Rpfinder_Vfantasy[i,])[1]
  if(Rpfinder_Vfantasy[i,j_Vfantasy]<5){
    reaper_pathfinder$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; reaper_pathfinder$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; reaper_pathfinder$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    reaper_pathfinder$VfantasyDE[i] = Rpfinder_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Rpfinder_Vgame[i,])[1]
  if(Rpfinder_Vgame[i,j_Vgame]<5){
    reaper_pathfinder$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; reaper_pathfinder$VgameColor[i] = vallejo_game$Color[j_Vgame]; reaper_pathfinder$VgameCode[i] = vallejo_game$Code[j_Vgame]
    reaper_pathfinder$VgameDE[i] = Rpfinder_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Rpfinder_Vmecha[i,])[1]
  if(Rpfinder_Vmecha[i,j_Vmecha]<5){
    reaper_pathfinder$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; reaper_pathfinder$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; reaper_pathfinder$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    reaper_pathfinder$VmechaDE[i] = Rpfinder_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Rpfinder_Vmodel[i,])[1]
  if(Rpfinder_Vmodel[i,j_Vmodel]<5){
    reaper_pathfinder$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; reaper_pathfinder$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; reaper_pathfinder$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    reaper_pathfinder$VmodelDE[i] = Rpfinder_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  reaper_pathfinder$APnolzurDE,
  reaper_pathfinder$APwarpaintDE,
  reaper_pathfinder$CbaseDE,
  reaper_pathfinder$CcontrastDE,
  reaper_pathfinder$CdryDE,
  reaper_pathfinder$ClayerDE,
  reaper_pathfinder$NocturnaDE,
  reaper_pathfinder$P3DE,
  reaper_pathfinder$RbonesDE,
  reaper_pathfinder$RcoreDE,
  # reaper_pathfinder$RpfinderDE,
  reaper_pathfinder$SfantasyDE,
  reaper_pathfinder$SscalecolDE,
  reaper_pathfinder$SwarfrontDE,
  reaper_pathfinder$VfantasyDE,
  reaper_pathfinder$VgameDE,
  reaper_pathfinder$VmechaDE,
  reaper_pathfinder$VmodelDE
)
reaper_pathfinder$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(reaper_pathfinder,"reaper_pathfinder.csv",sep=",",row.names = F,na = "")


## S75 Fantasy ####

s75_fantasy = as.data.frame(s75_fantasy)

s75_fantasy$APnolzurRGB = s75_fantasy$APnolzurColor = s75_fantasy$APnolzurDE = NA
s75_fantasy$APwarpaintRGB = s75_fantasy$APwarpaintColor = s75_fantasy$APwarpaintCode = s75_fantasy$APwarpaintDE = NA
s75_fantasy$CbaseRGB = s75_fantasy$CbaseColor = s75_fantasy$CbaseDE = NA
s75_fantasy$CcontrastRGBlow = s75_fantasy$CcontrastRGB = s75_fantasy$CcontrastRGBhigh = s75_fantasy$CcontrastColor = s75_fantasy$CcontrastDE = NA
s75_fantasy$CdryRGB = s75_fantasy$CdryColor = s75_fantasy$CdryDE = NA
s75_fantasy$ClayerRGB = s75_fantasy$ClayerColor = s75_fantasy$ClayerDE = NA
s75_fantasy$NocturnaRGB = s75_fantasy$NocturnaColor = s75_fantasy$NocturnaCode = s75_fantasy$NocturnaDE = NA
s75_fantasy$P3RGB = s75_fantasy$P3Color = s75_fantasy$P3Code = s75_fantasy$P3DE = NA
s75_fantasy$RbonesRGB = s75_fantasy$RbonesColor = s75_fantasy$RbonesCode = s75_fantasy$RbonesDE =NA
s75_fantasy$RcoreRGB = s75_fantasy$RcoreColor = s75_fantasy$RcoreCode = s75_fantasy$RcoreDE = NA
s75_fantasy$RpfinderRGB = s75_fantasy$RpfinderColor = s75_fantasy$RpfinderCode = s75_fantasy$RpfinderDE = NA
# s75_fantasy$SfantasyRGB = s75_fantasy$SfantasyColor = s75_fantasy$SfantasyCode = s75_fantasy$SfantasyDE = NA
s75_fantasy$SscalecolRGB = s75_fantasy$SscalecolColor = s75_fantasy$SscalecolCode = s75_fantasy$SscalecolDE = NA
s75_fantasy$SwarfrontRGB = s75_fantasy$SwarfrontColor = s75_fantasy$SwarfrontCode = s75_fantasy$SwarfrontDE = NA
s75_fantasy$VfantasyRGB = s75_fantasy$VfantasyColor = s75_fantasy$VfantasyCode = s75_fantasy$VfantasyDE = NA
s75_fantasy$VgameRGB = s75_fantasy$VgameColor = s75_fantasy$VgameCode = s75_fantasy$VgameDE = NA
s75_fantasy$VmechaRGB = s75_fantasy$VmechaColor = s75_fantasy$VmechaCode = s75_fantasy$VmechaDE = NA
s75_fantasy$VmodelRGB = s75_fantasy$VmodelColor = s75_fantasy$VmodelCode = s75_fantasy$VmodelDE = NA

for(i in 1:dim(s75_fantasy)[1]){
  j_APnolzur = which.min(Sfantasy_APnolzur[i,])
  if(Sfantasy_APnolzur[i,j_APnolzur]<5){
    s75_fantasy$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; s75_fantasy$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    s75_fantasy$APnolzurDE[i] = Sfantasy_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Sfantasy_APwarpaint[i,])[1]
  if(Sfantasy_APwarpaint[i,j_APwarpaint]<5){
    s75_fantasy$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; s75_fantasy$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; s75_fantasy$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    s75_fantasy$APwarpaintDE[i] = Sfantasy_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Sfantasy_Cbase[i,])[1]
  if(Sfantasy_Cbase[i,j_Cbase]<5){
    s75_fantasy$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; s75_fantasy$CbaseColor[i] = citadel_base$Color[j_Cbase]
    s75_fantasy$CbaseDE[i] = Sfantasy_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Sfantasy_Ccontrast[i,])[1]
  if(Sfantasy_Ccontrast[i,j_Ccontrast]<5){
    s75_fantasy$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; s75_fantasy$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; s75_fantasy$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; s75_fantasy$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    s75_fantasy$CcontrastDE[i] = Sfantasy_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Sfantasy_Cdry[i,])[1]
  if(Sfantasy_Cdry[i,j_Cdry]<5){
    s75_fantasy$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; s75_fantasy$CdryColor[i] = citadel_dry$Color[j_Cdry]
    s75_fantasy$CdryDE[i] = Sfantasy_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Sfantasy_Clayer[i,])[1]
  if(Sfantasy_Clayer[i,j_Clayer]<5){
    s75_fantasy$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; s75_fantasy$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    s75_fantasy$ClayerDE[i] = Sfantasy_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Sfantasy_Nocturna[i,])[1]
  if(Sfantasy_Nocturna[i,j_Nocturna]<5){
    s75_fantasy$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; s75_fantasy$NocturnaColor[i] = nocturna$Color[j_Nocturna]; s75_fantasy$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    s75_fantasy$NocturnaDE[i] = Sfantasy_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Sfantasy_P3[i,])[1]
  if(Sfantasy_P3[i,j_P3]<5){
    s75_fantasy$P3RGB[i] = p3$RGB[j_P3]; s75_fantasy$P3Color[i] = p3$Color[j_P3]; s75_fantasy$P3Code[i] = p3$Code[j_P3]
    s75_fantasy$P3DE[i] = Sfantasy_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Sfantasy_Rbones[i,])[1]
  if(Sfantasy_Rbones[i,j_Rbones]<5){
    s75_fantasy$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; s75_fantasy$RbonesColor[i] = reaper_bones$Color[j_Rbones]; s75_fantasy$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    s75_fantasy$RbonesDE[i] = Sfantasy_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Sfantasy_Rcore[i,])[1]
  if(Sfantasy_Rcore[i,j_Rcore]<5){
    s75_fantasy$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; s75_fantasy$RcoreColor[i] = reaper_core$Color[j_Rcore]; s75_fantasy$RcoreCode[i] = reaper_core$Code[j_Rcore]
    s75_fantasy$RcoreDE[i] = Sfantasy_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Sfantasy_Rpfinder[i,])[1]
  if(Sfantasy_Rpfinder[i,j_Rpfinder]<5){
    s75_fantasy$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; s75_fantasy$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; s75_fantasy$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    s75_fantasy$RpfinderDE[i] = Sfantasy_Rpfinder[i,j_Rpfinder]
  }
  
  # j_Sfantasy = which.min(Sfantasy_Sfantasy[i,])[1]
  # if(Sfantasy_Sfantasy[i,j_Sfantasy]<5){
  #   s75_fantasy$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; s75_fantasy$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; s75_fantasy$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
  #   s75_fantasy$SfantasyDE[i] = Sfantasy_Sfantasy[i,j_Sfantasy]
  # }
  
  j_Sscalecol = which.min(Sfantasy_Sscalecol[i,])[1]
  if(Sfantasy_Sscalecol[i,j_Sscalecol]<5){
    s75_fantasy$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; s75_fantasy$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; s75_fantasy$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    s75_fantasy$SscalecolDE[i] = Sfantasy_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Sfantasy_Swarfront[i,])[1]
  if(Sfantasy_Swarfront[i,j_Swarfront]<5){
    s75_fantasy$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; s75_fantasy$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; s75_fantasy$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    s75_fantasy$SwarfrontDE[i] = Sfantasy_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Sfantasy_Vfantasy[i,])[1]
  if(Sfantasy_Vfantasy[i,j_Vfantasy]<5){
    s75_fantasy$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; s75_fantasy$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; s75_fantasy$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    s75_fantasy$VfantasyDE[i] = Sfantasy_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Sfantasy_Vgame[i,])[1]
  if(Sfantasy_Vgame[i,j_Vgame]<5){
    s75_fantasy$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; s75_fantasy$VgameColor[i] = vallejo_game$Color[j_Vgame]; s75_fantasy$VgameCode[i] = vallejo_game$Code[j_Vgame]
    s75_fantasy$VgameDE[i] = Sfantasy_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Sfantasy_Vmecha[i,])[1]
  if(Sfantasy_Vmecha[i,j_Vmecha]<5){
    s75_fantasy$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; s75_fantasy$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; s75_fantasy$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    s75_fantasy$VmechaDE[i] = Sfantasy_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Sfantasy_Vmodel[i,])[1]
  if(Sfantasy_Vmodel[i,j_Vmodel]<5){
    s75_fantasy$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; s75_fantasy$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; s75_fantasy$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    s75_fantasy$VmodelDE[i] = Sfantasy_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  s75_fantasy$APnolzurDE,
  s75_fantasy$APwarpaintDE,
  s75_fantasy$CbaseDE,
  s75_fantasy$CcontrastDE,
  s75_fantasy$CdryDE,
  s75_fantasy$ClayerDE,
  s75_fantasy$NocturnaDE,
  s75_fantasy$P3DE,
  s75_fantasy$RbonesDE,
  s75_fantasy$RcoreDE,
  s75_fantasy$RpfinderDE,
  # s75_fantasy$SfantasyDE,
  s75_fantasy$SscalecolDE,
  s75_fantasy$SwarfrontDE,
  s75_fantasy$VfantasyDE,
  s75_fantasy$VgameDE,
  s75_fantasy$VmechaDE,
  s75_fantasy$VmodelDE
)
s75_fantasy$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(s75_fantasy,"s75_fantasy.csv",sep=",",row.names = F,na = "")


## S75 Scalecolor ####

s75_scalecolor = as.data.frame(s75_scalecolor)

s75_scalecolor$APnolzurRGB = s75_scalecolor$APnolzurColor = s75_scalecolor$APnolzurDE = NA
s75_scalecolor$APwarpaintRGB = s75_scalecolor$APwarpaintColor = s75_scalecolor$APwarpaintCode = s75_scalecolor$APwarpaintDE = NA
s75_scalecolor$CbaseRGB = s75_scalecolor$CbaseColor = s75_scalecolor$CbaseDE = NA
s75_scalecolor$CcontrastRGBlow = s75_scalecolor$CcontrastRGB = s75_scalecolor$CcontrastRGBhigh = s75_scalecolor$CcontrastColor = s75_scalecolor$CcontrastDE = NA
s75_scalecolor$CdryRGB = s75_scalecolor$CdryColor = s75_scalecolor$CdryDE = NA
s75_scalecolor$ClayerRGB = s75_scalecolor$ClayerColor = s75_scalecolor$ClayerDE = NA
s75_scalecolor$NocturnaRGB = s75_scalecolor$NocturnaColor = s75_scalecolor$NocturnaCode = s75_scalecolor$NocturnaDE = NA
s75_scalecolor$P3RGB = s75_scalecolor$P3Color = s75_scalecolor$P3Code = s75_scalecolor$P3DE = NA
s75_scalecolor$RbonesRGB = s75_scalecolor$RbonesColor = s75_scalecolor$RbonesCode = s75_scalecolor$RbonesDE =NA
s75_scalecolor$RcoreRGB = s75_scalecolor$RcoreColor = s75_scalecolor$RcoreCode = s75_scalecolor$RcoreDE = NA
s75_scalecolor$RpfinderRGB = s75_scalecolor$RpfinderColor = s75_scalecolor$RpfinderCode = s75_scalecolor$RpfinderDE = NA
s75_scalecolor$SfantasyRGB = s75_scalecolor$SfantasyColor = s75_scalecolor$SfantasyCode = s75_scalecolor$SfantasyDE = NA
# s75_scalecolor$SscalecolRGB = s75_scalecolor$SscalecolColor = s75_scalecolor$SscalecolCode = s75_scalecolor$SscalecolDE = NA
s75_scalecolor$SwarfrontRGB = s75_scalecolor$SwarfrontColor = s75_scalecolor$SwarfrontCode = s75_scalecolor$SwarfrontDE = NA
s75_scalecolor$VfantasyRGB = s75_scalecolor$VfantasyColor = s75_scalecolor$VfantasyCode = s75_scalecolor$VfantasyDE = NA
s75_scalecolor$VgameRGB = s75_scalecolor$VgameColor = s75_scalecolor$VgameCode = s75_scalecolor$VgameDE = NA
s75_scalecolor$VmechaRGB = s75_scalecolor$VmechaColor = s75_scalecolor$VmechaCode = s75_scalecolor$VmechaDE = NA
s75_scalecolor$VmodelRGB = s75_scalecolor$VmodelColor = s75_scalecolor$VmodelCode = s75_scalecolor$VmodelDE = NA

for(i in 1:dim(s75_scalecolor)[1]){
  j_APnolzur = which.min(Sscalecol_APnolzur[i,])
  if(Sscalecol_APnolzur[i,j_APnolzur]<5){
    s75_scalecolor$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; s75_scalecolor$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    s75_scalecolor$APnolzurDE[i] = Sscalecol_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Sscalecol_APwarpaint[i,])[1]
  if(Sscalecol_APwarpaint[i,j_APwarpaint]<5){
    s75_scalecolor$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; s75_scalecolor$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; s75_scalecolor$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    s75_scalecolor$APwarpaintDE[i] = Sscalecol_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Sscalecol_Cbase[i,])[1]
  if(Sscalecol_Cbase[i,j_Cbase]<5){
    s75_scalecolor$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; s75_scalecolor$CbaseColor[i] = citadel_base$Color[j_Cbase]
    s75_scalecolor$CbaseDE[i] = Sscalecol_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Sscalecol_Ccontrast[i,])[1]
  if(Sscalecol_Ccontrast[i,j_Ccontrast]<5){
    s75_scalecolor$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; s75_scalecolor$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; s75_scalecolor$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; s75_scalecolor$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    s75_scalecolor$CcontrastDE[i] = Sscalecol_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Sscalecol_Cdry[i,])[1]
  if(Sscalecol_Cdry[i,j_Cdry]<5){
    s75_scalecolor$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; s75_scalecolor$CdryColor[i] = citadel_dry$Color[j_Cdry]
    s75_scalecolor$CdryDE[i] = Sscalecol_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Sscalecol_Clayer[i,])[1]
  if(Sscalecol_Clayer[i,j_Clayer]<5){
    s75_scalecolor$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; s75_scalecolor$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    s75_scalecolor$ClayerDE[i] = Sscalecol_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Sscalecol_Nocturna[i,])[1]
  if(Sscalecol_Nocturna[i,j_Nocturna]<5){
    s75_scalecolor$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; s75_scalecolor$NocturnaColor[i] = nocturna$Color[j_Nocturna]; s75_scalecolor$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    s75_scalecolor$NocturnaDE[i] = Sscalecol_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Sscalecol_P3[i,])[1]
  if(Sscalecol_P3[i,j_P3]<5){
    s75_scalecolor$P3RGB[i] = p3$RGB[j_P3]; s75_scalecolor$P3Color[i] = p3$Color[j_P3]; s75_scalecolor$P3Code[i] = p3$Code[j_P3]
    s75_scalecolor$P3DE[i] = Sscalecol_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Sscalecol_Rbones[i,])[1]
  if(Sscalecol_Rbones[i,j_Rbones]<5){
    s75_scalecolor$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; s75_scalecolor$RbonesColor[i] = reaper_bones$Color[j_Rbones]; s75_scalecolor$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    s75_scalecolor$RbonesDE[i] = Sscalecol_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Sscalecol_Rcore[i,])[1]
  if(Sscalecol_Rcore[i,j_Rcore]<5){
    s75_scalecolor$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; s75_scalecolor$RcoreColor[i] = reaper_core$Color[j_Rcore]; s75_scalecolor$RcoreCode[i] = reaper_core$Code[j_Rcore]
    s75_scalecolor$RcoreDE[i] = Sscalecol_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Sscalecol_Rpfinder[i,])[1]
  if(Sscalecol_Rpfinder[i,j_Rpfinder]<5){
    s75_scalecolor$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; s75_scalecolor$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; s75_scalecolor$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    s75_scalecolor$RpfinderDE[i] = Sscalecol_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Sscalecol_Sfantasy[i,])[1]
  if(Sscalecol_Sfantasy[i,j_Sfantasy]<5){
    s75_scalecolor$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; s75_scalecolor$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; s75_scalecolor$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    s75_scalecolor$SfantasyDE[i] = Sscalecol_Sfantasy[i,j_Sfantasy]
  }
  
  # j_Sscalecol = which.min(Sscalecol_Sscalecol[i,])[1]
  # if(Sscalecol_Sscalecol[i,j_Sscalecol]<5){
  #   s75_scalecolor$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; s75_scalecolor$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; s75_scalecolor$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
  #   s75_scalecolor$SscalecolDE[i] = Sscalecol_Sscalecol[i,j_Sscalecol]
  # }
  
  j_Swarfront = which.min(Sscalecol_Swarfront[i,])[1]
  if(Sscalecol_Swarfront[i,j_Swarfront]<5){
    s75_scalecolor$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; s75_scalecolor$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; s75_scalecolor$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    s75_scalecolor$SwarfrontDE[i] = Sscalecol_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Sscalecol_Vfantasy[i,])[1]
  if(Sscalecol_Vfantasy[i,j_Vfantasy]<5){
    s75_scalecolor$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; s75_scalecolor$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; s75_scalecolor$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    s75_scalecolor$VfantasyDE[i] = Sscalecol_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Sscalecol_Vgame[i,])[1]
  if(Sscalecol_Vgame[i,j_Vgame]<5){
    s75_scalecolor$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; s75_scalecolor$VgameColor[i] = vallejo_game$Color[j_Vgame]; s75_scalecolor$VgameCode[i] = vallejo_game$Code[j_Vgame]
    s75_scalecolor$VgameDE[i] = Sscalecol_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Sscalecol_Vmecha[i,])[1]
  if(Sscalecol_Vmecha[i,j_Vmecha]<5){
    s75_scalecolor$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; s75_scalecolor$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; s75_scalecolor$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    s75_scalecolor$VmechaDE[i] = Sscalecol_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Sscalecol_Vmodel[i,])[1]
  if(Sscalecol_Vmodel[i,j_Vmodel]<5){
    s75_scalecolor$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; s75_scalecolor$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; s75_scalecolor$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    s75_scalecolor$VmodelDE[i] = Sscalecol_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  s75_scalecolor$APnolzurDE,
  s75_scalecolor$APwarpaintDE,
  s75_scalecolor$CbaseDE,
  s75_scalecolor$CcontrastDE,
  s75_scalecolor$CdryDE,
  s75_scalecolor$ClayerDE,
  s75_scalecolor$NocturnaDE,
  s75_scalecolor$P3DE,
  s75_scalecolor$RbonesDE,
  s75_scalecolor$RcoreDE,
  s75_scalecolor$RpfinderDE,
  s75_scalecolor$SfantasyDE,
  # s75_scalecolor$SscalecolDE,
  s75_scalecolor$SwarfrontDE,
  s75_scalecolor$VfantasyDE,
  s75_scalecolor$VgameDE,
  s75_scalecolor$VmechaDE,
  s75_scalecolor$VmodelDE
)
s75_scalecolor$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(s75_scalecolor,"s75_scalecolor.csv",sep=",",row.names = F,na = "")


## S75 WarFront ####

s75_warfront = as.data.frame(s75_warfront)

s75_warfront$APnolzurRGB = s75_warfront$APnolzurColor = s75_warfront$APnolzurDE = NA
s75_warfront$APwarpaintRGB = s75_warfront$APwarpaintColor = s75_warfront$APwarpaintCode = s75_warfront$APwarpaintDE = NA
s75_warfront$CbaseRGB = s75_warfront$CbaseColor = s75_warfront$CbaseDE = NA
s75_warfront$CcontrastRGBlow = s75_warfront$CcontrastRGB = s75_warfront$CcontrastRGBhigh = s75_warfront$CcontrastColor = s75_warfront$CcontrastDE = NA
s75_warfront$CdryRGB = s75_warfront$CdryColor = s75_warfront$CdryDE = NA
s75_warfront$ClayerRGB = s75_warfront$ClayerColor = s75_warfront$ClayerDE = NA
s75_warfront$NocturnaRGB = s75_warfront$NocturnaColor = s75_warfront$NocturnaCode = s75_warfront$NocturnaDE = NA
s75_warfront$P3RGB = s75_warfront$P3Color = s75_warfront$P3Code = s75_warfront$P3DE = NA
s75_warfront$RbonesRGB = s75_warfront$RbonesColor = s75_warfront$RbonesCode = s75_warfront$RbonesDE =NA
s75_warfront$RcoreRGB = s75_warfront$RcoreColor = s75_warfront$RcoreCode = s75_warfront$RcoreDE = NA
s75_warfront$RpfinderRGB = s75_warfront$RpfinderColor = s75_warfront$RpfinderCode = s75_warfront$RpfinderDE = NA
s75_warfront$SfantasyRGB = s75_warfront$SfantasyColor = s75_warfront$SfantasyCode = s75_warfront$SfantasyDE = NA
s75_warfront$SscalecolRGB = s75_warfront$SscalecolColor = s75_warfront$SscalecolCode = s75_warfront$SscalecolDE = NA
# s75_warfront$SwarfrontRGB = s75_warfront$SwarfrontColor = s75_warfront$SwarfrontCode = s75_warfront$SwarfrontDE = NA
s75_warfront$VfantasyRGB = s75_warfront$VfantasyColor = s75_warfront$VfantasyCode = s75_warfront$VfantasyDE = NA
s75_warfront$VgameRGB = s75_warfront$VgameColor = s75_warfront$VgameCode = s75_warfront$VgameDE = NA
s75_warfront$VmechaRGB = s75_warfront$VmechaColor = s75_warfront$VmechaCode = s75_warfront$VmechaDE = NA
s75_warfront$VmodelRGB = s75_warfront$VmodelColor = s75_warfront$VmodelCode = s75_warfront$VmodelDE = NA

for(i in 1:dim(s75_warfront)[1]){
  j_APnolzur = which.min(Swarfront_APnolzur[i,])
  if(Swarfront_APnolzur[i,j_APnolzur]<5){
    s75_warfront$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; s75_warfront$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    s75_warfront$APnolzurDE[i] = Swarfront_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Swarfront_APwarpaint[i,])[1]
  if(Swarfront_APwarpaint[i,j_APwarpaint]<5){
    s75_warfront$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; s75_warfront$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; s75_warfront$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    s75_warfront$APwarpaintDE[i] = Swarfront_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Swarfront_Cbase[i,])[1]
  if(Swarfront_Cbase[i,j_Cbase]<5){
    s75_warfront$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; s75_warfront$CbaseColor[i] = citadel_base$Color[j_Cbase]
    s75_warfront$CbaseDE[i] = Swarfront_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Swarfront_Ccontrast[i,])[1]
  if(Swarfront_Ccontrast[i,j_Ccontrast]<5){
    s75_warfront$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; s75_warfront$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; s75_warfront$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; s75_warfront$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    s75_warfront$CcontrastDE[i] = Swarfront_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Swarfront_Cdry[i,])[1]
  if(Swarfront_Cdry[i,j_Cdry]<5){
    s75_warfront$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; s75_warfront$CdryColor[i] = citadel_dry$Color[j_Cdry]
    s75_warfront$CdryDE[i] = Swarfront_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Swarfront_Clayer[i,])[1]
  if(Swarfront_Clayer[i,j_Clayer]<5){
    s75_warfront$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; s75_warfront$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    s75_warfront$ClayerDE[i] = Swarfront_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Swarfront_Nocturna[i,])[1]
  if(Swarfront_Nocturna[i,j_Nocturna]<5){
    s75_warfront$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; s75_warfront$NocturnaColor[i] = nocturna$Color[j_Nocturna]; s75_warfront$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    s75_warfront$NocturnaDE[i] = Swarfront_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Swarfront_P3[i,])[1]
  if(Swarfront_P3[i,j_P3]<5){
    s75_warfront$P3RGB[i] = p3$RGB[j_P3]; s75_warfront$P3Color[i] = p3$Color[j_P3]; s75_warfront$P3Code[i] = p3$Code[j_P3]
    s75_warfront$P3DE[i] = Swarfront_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Swarfront_Rbones[i,])[1]
  if(Swarfront_Rbones[i,j_Rbones]<5){
    s75_warfront$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; s75_warfront$RbonesColor[i] = reaper_bones$Color[j_Rbones]; s75_warfront$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    s75_warfront$RbonesDE[i] = Swarfront_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Swarfront_Rcore[i,])[1]
  if(Swarfront_Rcore[i,j_Rcore]<5){
    s75_warfront$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; s75_warfront$RcoreColor[i] = reaper_core$Color[j_Rcore]; s75_warfront$RcoreCode[i] = reaper_core$Code[j_Rcore]
    s75_warfront$RcoreDE[i] = Swarfront_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Swarfront_Rpfinder[i,])[1]
  if(Swarfront_Rpfinder[i,j_Rpfinder]<5){
    s75_warfront$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; s75_warfront$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; s75_warfront$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    s75_warfront$RpfinderDE[i] = Swarfront_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Swarfront_Sfantasy[i,])[1]
  if(Swarfront_Sfantasy[i,j_Sfantasy]<5){
    s75_warfront$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; s75_warfront$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; s75_warfront$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    s75_warfront$SfantasyDE[i] = Swarfront_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Swarfront_Sscalecol[i,])[1]
  if(Swarfront_Sscalecol[i,j_Sscalecol]<5){
    s75_warfront$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; s75_warfront$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; s75_warfront$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    s75_warfront$SscalecolDE[i] = Swarfront_Sscalecol[i,j_Sscalecol]
  }
  
  # j_Swarfront = which.min(Swarfront_Swarfront[i,])[1]
  # if(Swarfront_Swarfront[i,j_Swarfront]<5){
  #   s75_warfront$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; s75_warfront$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; s75_warfront$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
  #   s75_warfront$SwarfrontDE[i] = Swarfront_Swarfront[i,j_Swarfront]
  # }
  
  j_Vfantasy = which.min(Swarfront_Vfantasy[i,])[1]
  if(Swarfront_Vfantasy[i,j_Vfantasy]<5){
    s75_warfront$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; s75_warfront$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; s75_warfront$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    s75_warfront$VfantasyDE[i] = Swarfront_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Swarfront_Vgame[i,])[1]
  if(Swarfront_Vgame[i,j_Vgame]<5){
    s75_warfront$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; s75_warfront$VgameColor[i] = vallejo_game$Color[j_Vgame]; s75_warfront$VgameCode[i] = vallejo_game$Code[j_Vgame]
    s75_warfront$VgameDE[i] = Swarfront_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Swarfront_Vmecha[i,])[1]
  if(Swarfront_Vmecha[i,j_Vmecha]<5){
    s75_warfront$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; s75_warfront$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; s75_warfront$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    s75_warfront$VmechaDE[i] = Swarfront_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Swarfront_Vmodel[i,])[1]
  if(Swarfront_Vmodel[i,j_Vmodel]<5){
    s75_warfront$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; s75_warfront$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; s75_warfront$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    s75_warfront$VmodelDE[i] = Swarfront_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  s75_warfront$APnolzurDE,
  s75_warfront$APwarpaintDE,
  s75_warfront$CbaseDE,
  s75_warfront$CcontrastDE,
  s75_warfront$CdryDE,
  s75_warfront$ClayerDE,
  s75_warfront$NocturnaDE,
  s75_warfront$P3DE,
  s75_warfront$RbonesDE,
  s75_warfront$RcoreDE,
  s75_warfront$RpfinderDE,
  s75_warfront$SfantasyDE,
  s75_warfront$SscalecolDE,
  # s75_warfront$SwarfrontDE,
  s75_warfront$VfantasyDE,
  s75_warfront$VgameDE,
  s75_warfront$VmechaDE,
  s75_warfront$VmodelDE
)
s75_warfront$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(s75_warfront,"s75_warfront.csv",sep=",",row.names = F,na = "")


## Vallejo Fantasy Pro ####

vallejo_fantasy = as.data.frame(vallejo_fantasy)

vallejo_fantasy$APnolzurRGB = vallejo_fantasy$APnolzurColor = vallejo_fantasy$APnolzurDE = NA
vallejo_fantasy$APwarpaintRGB = vallejo_fantasy$APwarpaintColor = vallejo_fantasy$APwarpaintCode = vallejo_fantasy$APwarpaintDE = NA
vallejo_fantasy$CbaseRGB = vallejo_fantasy$CbaseColor = vallejo_fantasy$CbaseDE = NA
vallejo_fantasy$CcontrastRGBlow = vallejo_fantasy$CcontrastRGB = vallejo_fantasy$CcontrastRGBhigh = vallejo_fantasy$CcontrastColor = vallejo_fantasy$CcontrastDE = NA
vallejo_fantasy$CdryRGB = vallejo_fantasy$CdryColor = vallejo_fantasy$CdryDE = NA
vallejo_fantasy$ClayerRGB = vallejo_fantasy$ClayerColor = vallejo_fantasy$ClayerDE = NA
vallejo_fantasy$NocturnaRGB = vallejo_fantasy$NocturnaColor = vallejo_fantasy$NocturnaCode = vallejo_fantasy$NocturnaDE = NA
vallejo_fantasy$P3RGB = vallejo_fantasy$P3Color = vallejo_fantasy$P3Code = vallejo_fantasy$P3DE = NA
vallejo_fantasy$RbonesRGB = vallejo_fantasy$RbonesColor = vallejo_fantasy$RbonesCode = vallejo_fantasy$RbonesDE =NA
vallejo_fantasy$RcoreRGB = vallejo_fantasy$RcoreColor = vallejo_fantasy$RcoreCode = vallejo_fantasy$RcoreDE = NA
vallejo_fantasy$RpfinderRGB = vallejo_fantasy$RpfinderColor = vallejo_fantasy$RpfinderCode = vallejo_fantasy$RpfinderDE = NA
vallejo_fantasy$SfantasyRGB = vallejo_fantasy$SfantasyColor = vallejo_fantasy$SfantasyCode = vallejo_fantasy$SfantasyDE = NA
vallejo_fantasy$SscalecolRGB = vallejo_fantasy$SscalecolColor = vallejo_fantasy$SscalecolCode = vallejo_fantasy$SscalecolDE = NA
vallejo_fantasy$SwarfrontRGB = vallejo_fantasy$SwarfrontColor = vallejo_fantasy$SwarfrontCode = vallejo_fantasy$SwarfrontDE = NA
# vallejo_fantasy$VfantasyRGB = vallejo_fantasy$VfantasyColor = vallejo_fantasy$VfantasyCode = vallejo_fantasy$VfantasyDE = NA
vallejo_fantasy$VgameRGB = vallejo_fantasy$VgameColor = vallejo_fantasy$VgameCode = vallejo_fantasy$VgameDE = NA
vallejo_fantasy$VmechaRGB = vallejo_fantasy$VmechaColor = vallejo_fantasy$VmechaCode = vallejo_fantasy$VmechaDE = NA
vallejo_fantasy$VmodelRGB = vallejo_fantasy$VmodelColor = vallejo_fantasy$VmodelCode = vallejo_fantasy$VmodelDE = NA

for(i in 1:dim(vallejo_fantasy)[1]){
  j_APnolzur = which.min(Vfantasy_APnolzur[i,])
  if(Vfantasy_APnolzur[i,j_APnolzur]<5){
    vallejo_fantasy$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; vallejo_fantasy$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    vallejo_fantasy$APnolzurDE[i] = Vfantasy_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Vfantasy_APwarpaint[i,])[1]
  if(Vfantasy_APwarpaint[i,j_APwarpaint]<5){
    vallejo_fantasy$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; vallejo_fantasy$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; vallejo_fantasy$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    vallejo_fantasy$APwarpaintDE[i] = Vfantasy_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Vfantasy_Cbase[i,])[1]
  if(Vfantasy_Cbase[i,j_Cbase]<5){
    vallejo_fantasy$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; vallejo_fantasy$CbaseColor[i] = citadel_base$Color[j_Cbase]
    vallejo_fantasy$CbaseDE[i] = Vfantasy_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Vfantasy_Ccontrast[i,])[1]
  if(Vfantasy_Ccontrast[i,j_Ccontrast]<5){
    vallejo_fantasy$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; vallejo_fantasy$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; vallejo_fantasy$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; vallejo_fantasy$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    vallejo_fantasy$CcontrastDE[i] = Vfantasy_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Vfantasy_Cdry[i,])[1]
  if(Vfantasy_Cdry[i,j_Cdry]<5){
    vallejo_fantasy$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; vallejo_fantasy$CdryColor[i] = citadel_dry$Color[j_Cdry]
    vallejo_fantasy$CdryDE[i] = Vfantasy_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Vfantasy_Clayer[i,])[1]
  if(Vfantasy_Clayer[i,j_Clayer]<5){
    vallejo_fantasy$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; vallejo_fantasy$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    vallejo_fantasy$ClayerDE[i] = Vfantasy_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Vfantasy_Nocturna[i,])[1]
  if(Vfantasy_Nocturna[i,j_Nocturna]<5){
    vallejo_fantasy$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; vallejo_fantasy$NocturnaColor[i] = nocturna$Color[j_Nocturna]; vallejo_fantasy$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    vallejo_fantasy$NocturnaDE[i] = Vfantasy_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Vfantasy_P3[i,])[1]
  if(Vfantasy_P3[i,j_P3]<5){
    vallejo_fantasy$P3RGB[i] = p3$RGB[j_P3]; vallejo_fantasy$P3Color[i] = p3$Color[j_P3]; vallejo_fantasy$P3Code[i] = p3$Code[j_P3]
    vallejo_fantasy$P3DE[i] = Vfantasy_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Vfantasy_Rbones[i,])[1]
  if(Vfantasy_Rbones[i,j_Rbones]<5){
    vallejo_fantasy$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; vallejo_fantasy$RbonesColor[i] = reaper_bones$Color[j_Rbones]; vallejo_fantasy$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    vallejo_fantasy$RbonesDE[i] = Vfantasy_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Vfantasy_Rcore[i,])[1]
  if(Vfantasy_Rcore[i,j_Rcore]<5){
    vallejo_fantasy$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; vallejo_fantasy$RcoreColor[i] = reaper_core$Color[j_Rcore]; vallejo_fantasy$RcoreCode[i] = reaper_core$Code[j_Rcore]
    vallejo_fantasy$RcoreDE[i] = Vfantasy_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Vfantasy_Rpfinder[i,])[1]
  if(Vfantasy_Rpfinder[i,j_Rpfinder]<5){
    vallejo_fantasy$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; vallejo_fantasy$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; vallejo_fantasy$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    vallejo_fantasy$RpfinderDE[i] = Vfantasy_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Vfantasy_Sfantasy[i,])[1]
  if(Vfantasy_Sfantasy[i,j_Sfantasy]<5){
    vallejo_fantasy$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; vallejo_fantasy$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; vallejo_fantasy$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    vallejo_fantasy$SfantasyDE[i] = Vfantasy_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Vfantasy_Sscalecol[i,])[1]
  if(Vfantasy_Sscalecol[i,j_Sscalecol]<5){
    vallejo_fantasy$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; vallejo_fantasy$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; vallejo_fantasy$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    vallejo_fantasy$SscalecolDE[i] = Vfantasy_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Vfantasy_Swarfront[i,])[1]
  if(Vfantasy_Swarfront[i,j_Swarfront]<5){
    vallejo_fantasy$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; vallejo_fantasy$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; vallejo_fantasy$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    vallejo_fantasy$SwarfrontDE[i] = Vfantasy_Swarfront[i,j_Swarfront]
  }
  
  # j_Vfantasy = which.min(Vfantasy_Vfantasy[i,])[1]
  # if(Vfantasy_Vfantasy[i,j_Vfantasy]<5){
  #   vallejo_fantasy$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; vallejo_fantasy$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; vallejo_fantasy$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
  #   vallejo_fantasy$VfantasyDE[i] = Vfantasy_Vfantasy[i,j_Vfantasy]
  # }
  
  j_Vgame = which.min(Vfantasy_Vgame[i,])[1]
  if(Vfantasy_Vgame[i,j_Vgame]<5){
    vallejo_fantasy$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; vallejo_fantasy$VgameColor[i] = vallejo_game$Color[j_Vgame]; vallejo_fantasy$VgameCode[i] = vallejo_game$Code[j_Vgame]
    vallejo_fantasy$VgameDE[i] = Vfantasy_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Vfantasy_Vmecha[i,])[1]
  if(Vfantasy_Vmecha[i,j_Vmecha]<5){
    vallejo_fantasy$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; vallejo_fantasy$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; vallejo_fantasy$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    vallejo_fantasy$VmechaDE[i] = Vfantasy_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Vfantasy_Vmodel[i,])[1]
  if(Vfantasy_Vmodel[i,j_Vmodel]<5){
    vallejo_fantasy$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; vallejo_fantasy$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; vallejo_fantasy$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    vallejo_fantasy$VmodelDE[i] = Vfantasy_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  vallejo_fantasy$APnolzurDE,
  vallejo_fantasy$APwarpaintDE,
  vallejo_fantasy$CbaseDE,
  vallejo_fantasy$CcontrastDE,
  vallejo_fantasy$CdryDE,
  vallejo_fantasy$ClayerDE,
  vallejo_fantasy$NocturnaDE,
  vallejo_fantasy$P3DE,
  vallejo_fantasy$RbonesDE,
  vallejo_fantasy$RcoreDE,
  vallejo_fantasy$RpfinderDE,
  vallejo_fantasy$SfantasyDE,
  vallejo_fantasy$SscalecolDE,
  vallejo_fantasy$SwarfrontDE,
  # vallejo_fantasy$VfantasyDE,
  vallejo_fantasy$VgameDE,
  vallejo_fantasy$VmechaDE,
  vallejo_fantasy$VmodelDE
)
vallejo_fantasy$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(vallejo_fantasy,"vallejo_fantasy.csv",sep=",",row.names = F,na = "")


## Vallejo Game ####

vallejo_game = as.data.frame(vallejo_game)

vallejo_game$APnolzurRGB = vallejo_game$APnolzurColor = vallejo_game$APnolzurDE = NA
vallejo_game$APwarpaintRGB = vallejo_game$APwarpaintColor = vallejo_game$APwarpaintCode = vallejo_game$APwarpaintDE = NA
vallejo_game$CbaseRGB = vallejo_game$CbaseColor = vallejo_game$CbaseDE = NA
vallejo_game$CcontrastRGBlow = vallejo_game$CcontrastRGB = vallejo_game$CcontrastRGBhigh = vallejo_game$CcontrastColor = vallejo_game$CcontrastDE = NA
vallejo_game$CdryRGB = vallejo_game$CdryColor = vallejo_game$CdryDE = NA
vallejo_game$ClayerRGB = vallejo_game$ClayerColor = vallejo_game$ClayerDE = NA
vallejo_game$NocturnaRGB = vallejo_game$NocturnaColor = vallejo_game$NocturnaCode = vallejo_game$NocturnaDE = NA
vallejo_game$P3RGB = vallejo_game$P3Color = vallejo_game$P3Code = vallejo_game$P3DE = NA
vallejo_game$RbonesRGB = vallejo_game$RbonesColor = vallejo_game$RbonesCode = vallejo_game$RbonesDE =NA
vallejo_game$RcoreRGB = vallejo_game$RcoreColor = vallejo_game$RcoreCode = vallejo_game$RcoreDE = NA
vallejo_game$RpfinderRGB = vallejo_game$RpfinderColor = vallejo_game$RpfinderCode = vallejo_game$RpfinderDE = NA
vallejo_game$SfantasyRGB = vallejo_game$SfantasyColor = vallejo_game$SfantasyCode = vallejo_game$SfantasyDE = NA
vallejo_game$SscalecolRGB = vallejo_game$SscalecolColor = vallejo_game$SscalecolCode = vallejo_game$SscalecolDE = NA
vallejo_game$SwarfrontRGB = vallejo_game$SwarfrontColor = vallejo_game$SwarfrontCode = vallejo_game$SwarfrontDE = NA
vallejo_game$VfantasyRGB = vallejo_game$VfantasyColor = vallejo_game$VfantasyCode = vallejo_game$VfantasyDE = NA
# vallejo_game$VgameRGB = vallejo_game$VgameColor = vallejo_game$VgameCode = vallejo_game$VgameDE = NA
vallejo_game$VmechaRGB = vallejo_game$VmechaColor = vallejo_game$VmechaCode = vallejo_game$VmechaDE = NA
vallejo_game$VmodelRGB = vallejo_game$VmodelColor = vallejo_game$VmodelCode = vallejo_game$VmodelDE = NA

for(i in 1:dim(vallejo_game)[1]){
  j_APnolzur = which.min(Vgame_APnolzur[i,])
  if(Vgame_APnolzur[i,j_APnolzur]<5){
    vallejo_game$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; vallejo_game$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    vallejo_game$APnolzurDE[i] = Vgame_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Vgame_APwarpaint[i,])[1]
  if(Vgame_APwarpaint[i,j_APwarpaint]<5){
    vallejo_game$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; vallejo_game$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; vallejo_game$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    vallejo_game$APwarpaintDE[i] = Vgame_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Vgame_Cbase[i,])[1]
  if(Vgame_Cbase[i,j_Cbase]<5){
    vallejo_game$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; vallejo_game$CbaseColor[i] = citadel_base$Color[j_Cbase]
    vallejo_game$CbaseDE[i] = Vgame_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Vgame_Ccontrast[i,])[1]
  if(Vgame_Ccontrast[i,j_Ccontrast]<5){
    vallejo_game$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; vallejo_game$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; vallejo_game$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; vallejo_game$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    vallejo_game$CcontrastDE[i] = Vgame_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Vgame_Cdry[i,])[1]
  if(Vgame_Cdry[i,j_Cdry]<5){
    vallejo_game$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; vallejo_game$CdryColor[i] = citadel_dry$Color[j_Cdry]
    vallejo_game$CdryDE[i] = Vgame_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Vgame_Clayer[i,])[1]
  if(Vgame_Clayer[i,j_Clayer]<5){
    vallejo_game$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; vallejo_game$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    vallejo_game$ClayerDE[i] = Vgame_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Vgame_Nocturna[i,])[1]
  if(Vgame_Nocturna[i,j_Nocturna]<5){
    vallejo_game$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; vallejo_game$NocturnaColor[i] = nocturna$Color[j_Nocturna]; vallejo_game$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    vallejo_game$NocturnaDE[i] = Vgame_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Vgame_P3[i,])[1]
  if(Vgame_P3[i,j_P3]<5){
    vallejo_game$P3RGB[i] = p3$RGB[j_P3]; vallejo_game$P3Color[i] = p3$Color[j_P3]; vallejo_game$P3Code[i] = p3$Code[j_P3]
    vallejo_game$P3DE[i] = Vgame_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Vgame_Rbones[i,])[1]
  if(Vgame_Rbones[i,j_Rbones]<5){
    vallejo_game$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; vallejo_game$RbonesColor[i] = reaper_bones$Color[j_Rbones]; vallejo_game$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    vallejo_game$RbonesDE[i] = Vgame_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Vgame_Rcore[i,])[1]
  if(Vgame_Rcore[i,j_Rcore]<5){
    vallejo_game$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; vallejo_game$RcoreColor[i] = reaper_core$Color[j_Rcore]; vallejo_game$RcoreCode[i] = reaper_core$Code[j_Rcore]
    vallejo_game$RcoreDE[i] = Vgame_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Vgame_Rpfinder[i,])[1]
  if(Vgame_Rpfinder[i,j_Rpfinder]<5){
    vallejo_game$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; vallejo_game$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; vallejo_game$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    vallejo_game$RpfinderDE[i] = Vgame_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Vgame_Sfantasy[i,])[1]
  if(Vgame_Sfantasy[i,j_Sfantasy]<5){
    vallejo_game$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; vallejo_game$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; vallejo_game$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    vallejo_game$SfantasyDE[i] = Vgame_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Vgame_Sscalecol[i,])[1]
  if(Vgame_Sscalecol[i,j_Sscalecol]<5){
    vallejo_game$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; vallejo_game$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; vallejo_game$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    vallejo_game$SscalecolDE[i] = Vgame_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Vgame_Swarfront[i,])[1]
  if(Vgame_Swarfront[i,j_Swarfront]<5){
    vallejo_game$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; vallejo_game$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; vallejo_game$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    vallejo_game$SwarfrontDE[i] = Vgame_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Vgame_Vfantasy[i,])[1]
  if(Vgame_Vfantasy[i,j_Vfantasy]<5){
    vallejo_game$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; vallejo_game$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; vallejo_game$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    vallejo_game$VfantasyDE[i] = Vgame_Vfantasy[i,j_Vfantasy]
  }
  
  # j_Vgame = which.min(Vgame_Vgame[i,])[1]
  # if(Vgame_Vgame[i,j_Vgame]<5){
  #   vallejo_game$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; vallejo_game$VgameColor[i] = vallejo_game$Color[j_Vgame]; vallejo_game$VgameCode[i] = vallejo_game$Code[j_Vgame]
  #   vallejo_game$VgameDE[i] = Vgame_Vgame[i,j_Vgame]
  # }
  
  j_Vmecha = which.min(Vgame_Vmecha[i,])[1]
  if(Vgame_Vmecha[i,j_Vmecha]<5){
    vallejo_game$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; vallejo_game$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; vallejo_game$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    vallejo_game$VmechaDE[i] = Vgame_Vmecha[i,j_Vmecha]
  }
  
  j_Vmodel = which.min(Vgame_Vmodel[i,])[1]
  if(Vgame_Vmodel[i,j_Vmodel]<5){
    vallejo_game$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; vallejo_game$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; vallejo_game$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    vallejo_game$VmodelDE[i] = Vgame_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  vallejo_game$APnolzurDE,
  vallejo_game$APwarpaintDE,
  vallejo_game$CbaseDE,
  vallejo_game$CcontrastDE,
  vallejo_game$CdryDE,
  vallejo_game$ClayerDE,
  vallejo_game$NocturnaDE,
  vallejo_game$P3DE,
  vallejo_game$RbonesDE,
  vallejo_game$RcoreDE,
  vallejo_game$RpfinderDE,
  vallejo_game$SfantasyDE,
  vallejo_game$SscalecolDE,
  vallejo_game$SwarfrontDE,
  vallejo_game$VfantasyDE,
  # vallejo_game$VgameDE,
  vallejo_game$VmechaDE,
  vallejo_game$VmodelDE
)
vallejo_game$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(vallejo_game,"vallejo_game.csv",sep=",",row.names = F,na = "")


## Vallejo Mecha ####

vallejo_mecha = as.data.frame(vallejo_mecha)

vallejo_mecha$APnolzurRGB = vallejo_mecha$APnolzurColor = vallejo_mecha$APnolzurDE = NA
vallejo_mecha$APwarpaintRGB = vallejo_mecha$APwarpaintColor = vallejo_mecha$APwarpaintCode = vallejo_mecha$APwarpaintDE = NA
vallejo_mecha$CbaseRGB = vallejo_mecha$CbaseColor = vallejo_mecha$CbaseDE = NA
vallejo_mecha$CcontrastRGBlow = vallejo_mecha$CcontrastRGB = vallejo_mecha$CcontrastRGBhigh = vallejo_mecha$CcontrastColor = vallejo_mecha$CcontrastDE = NA
vallejo_mecha$CdryRGB = vallejo_mecha$CdryColor = vallejo_mecha$CdryDE = NA
vallejo_mecha$ClayerRGB = vallejo_mecha$ClayerColor = vallejo_mecha$ClayerDE = NA
vallejo_mecha$NocturnaRGB = vallejo_mecha$NocturnaColor = vallejo_mecha$NocturnaCode = vallejo_mecha$NocturnaDE = NA
vallejo_mecha$P3RGB = vallejo_mecha$P3Color = vallejo_mecha$P3Code = vallejo_mecha$P3DE = NA
vallejo_mecha$RbonesRGB = vallejo_mecha$RbonesColor = vallejo_mecha$RbonesCode = vallejo_mecha$RbonesDE =NA
vallejo_mecha$RcoreRGB = vallejo_mecha$RcoreColor = vallejo_mecha$RcoreCode = vallejo_mecha$RcoreDE = NA
vallejo_mecha$RpfinderRGB = vallejo_mecha$RpfinderColor = vallejo_mecha$RpfinderCode = vallejo_mecha$RpfinderDE = NA
vallejo_mecha$SfantasyRGB = vallejo_mecha$SfantasyColor = vallejo_mecha$SfantasyCode = vallejo_mecha$SfantasyDE = NA
vallejo_mecha$SscalecolRGB = vallejo_mecha$SscalecolColor = vallejo_mecha$SscalecolCode = vallejo_mecha$SscalecolDE = NA
vallejo_mecha$SwarfrontRGB = vallejo_mecha$SwarfrontColor = vallejo_mecha$SwarfrontCode = vallejo_mecha$SwarfrontDE = NA
vallejo_mecha$VfantasyRGB = vallejo_mecha$VfantasyColor = vallejo_mecha$VfantasyCode = vallejo_mecha$VfantasyDE = NA
vallejo_mecha$VgameRGB = vallejo_mecha$VgameColor = vallejo_mecha$VgameCode = vallejo_mecha$VgameDE = NA
# vallejo_mecha$VmechaRGB = vallejo_mecha$VmechaColor = vallejo_mecha$VmechaCode = vallejo_mecha$VmechaDE = NA
vallejo_mecha$VmodelRGB = vallejo_mecha$VmodelColor = vallejo_mecha$VmodelCode = vallejo_mecha$VmodelDE = NA

for(i in 1:dim(vallejo_mecha)[1]){
  j_APnolzur = which.min(Vmecha_APnolzur[i,])
  if(Vmecha_APnolzur[i,j_APnolzur]<5){
    vallejo_mecha$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; vallejo_mecha$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    vallejo_mecha$APnolzurDE[i] = Vmecha_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Vmecha_APwarpaint[i,])[1]
  if(Vmecha_APwarpaint[i,j_APwarpaint]<5){
    vallejo_mecha$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; vallejo_mecha$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; vallejo_mecha$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    vallejo_mecha$APwarpaintDE[i] = Vmecha_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Vmecha_Cbase[i,])[1]
  if(Vmecha_Cbase[i,j_Cbase]<5){
    vallejo_mecha$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; vallejo_mecha$CbaseColor[i] = citadel_base$Color[j_Cbase]
    vallejo_mecha$CbaseDE[i] = Vmecha_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Vmecha_Ccontrast[i,])[1]
  if(Vmecha_Ccontrast[i,j_Ccontrast]<5){
    vallejo_mecha$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; vallejo_mecha$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; vallejo_mecha$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; vallejo_mecha$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    vallejo_mecha$CcontrastDE[i] = Vmecha_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Vmecha_Cdry[i,])[1]
  if(Vmecha_Cdry[i,j_Cdry]<5){
    vallejo_mecha$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; vallejo_mecha$CdryColor[i] = citadel_dry$Color[j_Cdry]
    vallejo_mecha$CdryDE[i] = Vmecha_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Vmecha_Clayer[i,])[1]
  if(Vmecha_Clayer[i,j_Clayer]<5){
    vallejo_mecha$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; vallejo_mecha$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    vallejo_mecha$ClayerDE[i] = Vmecha_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Vmecha_Nocturna[i,])[1]
  if(Vmecha_Nocturna[i,j_Nocturna]<5){
    vallejo_mecha$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; vallejo_mecha$NocturnaColor[i] = nocturna$Color[j_Nocturna]; vallejo_mecha$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    vallejo_mecha$NocturnaDE[i] = Vmecha_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Vmecha_P3[i,])[1]
  if(Vmecha_P3[i,j_P3]<5){
    vallejo_mecha$P3RGB[i] = p3$RGB[j_P3]; vallejo_mecha$P3Color[i] = p3$Color[j_P3]; vallejo_mecha$P3Code[i] = p3$Code[j_P3]
    vallejo_mecha$P3DE[i] = Vmecha_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Vmecha_Rbones[i,])[1]
  if(Vmecha_Rbones[i,j_Rbones]<5){
    vallejo_mecha$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; vallejo_mecha$RbonesColor[i] = reaper_bones$Color[j_Rbones]; vallejo_mecha$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    vallejo_mecha$RbonesDE[i] = Vmecha_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Vmecha_Rcore[i,])[1]
  if(Vmecha_Rcore[i,j_Rcore]<5){
    vallejo_mecha$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; vallejo_mecha$RcoreColor[i] = reaper_core$Color[j_Rcore]; vallejo_mecha$RcoreCode[i] = reaper_core$Code[j_Rcore]
    vallejo_mecha$RcoreDE[i] = Vmecha_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Vmecha_Rpfinder[i,])[1]
  if(Vmecha_Rpfinder[i,j_Rpfinder]<5){
    vallejo_mecha$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; vallejo_mecha$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; vallejo_mecha$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    vallejo_mecha$RpfinderDE[i] = Vmecha_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Vmecha_Sfantasy[i,])[1]
  if(Vmecha_Sfantasy[i,j_Sfantasy]<5){
    vallejo_mecha$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; vallejo_mecha$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; vallejo_mecha$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    vallejo_mecha$SfantasyDE[i] = Vmecha_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Vmecha_Sscalecol[i,])[1]
  if(Vmecha_Sscalecol[i,j_Sscalecol]<5){
    vallejo_mecha$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; vallejo_mecha$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; vallejo_mecha$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    vallejo_mecha$SscalecolDE[i] = Vmecha_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Vmecha_Swarfront[i,])[1]
  if(Vmecha_Swarfront[i,j_Swarfront]<5){
    vallejo_mecha$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; vallejo_mecha$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; vallejo_mecha$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    vallejo_mecha$SwarfrontDE[i] = Vmecha_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Vmecha_Vfantasy[i,])[1]
  if(Vmecha_Vfantasy[i,j_Vfantasy]<5){
    vallejo_mecha$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; vallejo_mecha$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; vallejo_mecha$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    vallejo_mecha$VfantasyDE[i] = Vmecha_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Vmecha_Vgame[i,])[1]
  if(Vmecha_Vgame[i,j_Vgame]<5){
    vallejo_mecha$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; vallejo_mecha$VgameColor[i] = vallejo_game$Color[j_Vgame]; vallejo_mecha$VgameCode[i] = vallejo_game$Code[j_Vgame]
    vallejo_mecha$VgameDE[i] = Vmecha_Vgame[i,j_Vgame]
  }
  
  # j_Vmecha = which.min(Vmecha_Vmecha[i,])[1]
  # if(Vmecha_Vmecha[i,j_Vmecha]<5){
  #   vallejo_mecha$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; vallejo_mecha$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; vallejo_mecha$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
  #   vallejo_mecha$VmechaDE[i] = Vmecha_Vmecha[i,j_Vmecha]
  # }
  
  j_Vmodel = which.min(Vmecha_Vmodel[i,])[1]
  if(Vmecha_Vmodel[i,j_Vmodel]<5){
    vallejo_mecha$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; vallejo_mecha$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; vallejo_mecha$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
    vallejo_mecha$VmodelDE[i] = Vmecha_Vmodel[i,j_Vmodel]
  }
}


index = cbind(
  vallejo_mecha$APnolzurDE,
  vallejo_mecha$APwarpaintDE,
  vallejo_mecha$CbaseDE,
  vallejo_mecha$CcontrastDE,
  vallejo_mecha$CdryDE,
  vallejo_mecha$ClayerDE,
  vallejo_mecha$NocturnaDE,
  vallejo_mecha$P3DE,
  vallejo_mecha$RbonesDE,
  vallejo_mecha$RcoreDE,
  vallejo_mecha$RpfinderDE,
  vallejo_mecha$SfantasyDE,
  vallejo_mecha$SscalecolDE,
  vallejo_mecha$SwarfrontDE,
  vallejo_mecha$VfantasyDE,
  vallejo_mecha$VgameDE,
  # vallejo_mecha$VmechaDE,
  vallejo_mecha$VmodelDE
)
vallejo_mecha$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(vallejo_mecha,"vallejo_mecha.csv",sep=",",row.names = F,na = "")


## Vallejo Model ####

vallejo_model = as.data.frame(vallejo_model)

vallejo_model$APnolzurRGB = vallejo_model$APnolzurColor = vallejo_model$APnolzurDE = NA
vallejo_model$APwarpaintRGB = vallejo_model$APwarpaintColor = vallejo_model$APwarpaintCode = vallejo_model$APwarpaintDE = NA
vallejo_model$CbaseRGB = vallejo_model$CbaseColor = vallejo_model$CbaseDE = NA
vallejo_model$CcontrastRGBlow = vallejo_model$CcontrastRGB = vallejo_model$CcontrastRGBhigh = vallejo_model$CcontrastColor = vallejo_model$CcontrastDE = NA
vallejo_model$CdryRGB = vallejo_model$CdryColor = vallejo_model$CdryDE = NA
vallejo_model$ClayerRGB = vallejo_model$ClayerColor = vallejo_model$ClayerDE = NA
vallejo_model$NocturnaRGB = vallejo_model$NocturnaColor = vallejo_model$NocturnaCode = vallejo_model$NocturnaDE = NA
vallejo_model$P3RGB = vallejo_model$P3Color = vallejo_model$P3Code = vallejo_model$P3DE = NA
vallejo_model$RbonesRGB = vallejo_model$RbonesColor = vallejo_model$RbonesCode = vallejo_model$RbonesDE =NA
vallejo_model$RcoreRGB = vallejo_model$RcoreColor = vallejo_model$RcoreCode = vallejo_model$RcoreDE = NA
vallejo_model$RpfinderRGB = vallejo_model$RpfinderColor = vallejo_model$RpfinderCode = vallejo_model$RpfinderDE = NA
vallejo_model$SfantasyRGB = vallejo_model$SfantasyColor = vallejo_model$SfantasyCode = vallejo_model$SfantasyDE = NA
vallejo_model$SscalecolRGB = vallejo_model$SscalecolColor = vallejo_model$SscalecolCode = vallejo_model$SscalecolDE = NA
vallejo_model$SwarfrontRGB = vallejo_model$SwarfrontColor = vallejo_model$SwarfrontCode = vallejo_model$SwarfrontDE = NA
vallejo_model$VfantasyRGB = vallejo_model$VfantasyColor = vallejo_model$VfantasyCode = vallejo_model$VfantasyDE = NA
vallejo_model$VgameRGB = vallejo_model$VgameColor = vallejo_model$VgameCode = vallejo_model$VgameDE = NA
vallejo_model$VmechaRGB = vallejo_model$VmechaColor = vallejo_model$VmechaCode = vallejo_model$VmechaDE = NA
# vallejo_model$VmodelRGB = vallejo_model$VmodelColor = vallejo_model$VmodelCode = vallejo_model$VmodelDE = NA

for(i in 1:dim(vallejo_model)[1]){
  j_APnolzur = which.min(Vmodel_APnolzur[i,])
  if(Vmodel_APnolzur[i,j_APnolzur]<5){
    vallejo_model$APnolzurRGB[i] = armypainter_nolzur$RGB[j_APnolzur]; vallejo_model$APnolzurColor[i] = armypainter_nolzur$Color[j_APnolzur]
    vallejo_model$APnolzurDE[i] = Vmodel_APnolzur[i,j_APnolzur]
  }
  
  j_APwarpaint = which.min(Vmodel_APwarpaint[i,])[1]
  if(Vmodel_APwarpaint[i,j_APwarpaint]<5){
    vallejo_model$APwarpaintRGB[i] = armypainter_warpaint$RGB[j_APwarpaint]; vallejo_model$APwarpaintColor[i] = armypainter_warpaint$Color[j_APwarpaint]; vallejo_model$APwarpaintCode[i] = armypainter_warpaint$Code[j_APwarpaint]
    vallejo_model$APwarpaintDE[i] = Vmodel_APwarpaint[i,j_APwarpaint]
  }
  
  j_Cbase = which.min(Vmodel_Cbase[i,])[1]
  if(Vmodel_Cbase[i,j_Cbase]<5){
    vallejo_model$CbaseRGB[i] = citadel_base$RGB[j_Cbase]; vallejo_model$CbaseColor[i] = citadel_base$Color[j_Cbase]
    vallejo_model$CbaseDE[i] = Vmodel_Cbase[i,j_Cbase]
  }
  
  j_Ccontrast = which.min(Vmodel_Ccontrast[i,])[1]
  if(Vmodel_Ccontrast[i,j_Ccontrast]<5){
    vallejo_model$CcontrastRGB[i] = citadel_contrast$RGB[j_Ccontrast]; vallejo_model$CcontrastColor[i] = citadel_contrast$Color[j_Ccontrast]; vallejo_model$CcontrastRGBhigh[i] = citadel_contrast$RGBhigh[j_Ccontrast]; vallejo_model$CcontrastRGBlow[i] = citadel_contrast$RGBlow[j_Ccontrast]
    vallejo_model$CcontrastDE[i] = Vmodel_Ccontrast[i,j_Ccontrast]
  }
  
  j_Cdry = which.min(Vmodel_Cdry[i,])[1]
  if(Vmodel_Cdry[i,j_Cdry]<5){
    vallejo_model$CdryRGB[i] = citadel_dry$RGB[j_Cdry]; vallejo_model$CdryColor[i] = citadel_dry$Color[j_Cdry]
    vallejo_model$CdryDE[i] = Vmodel_Cdry[i,j_Cdry]
  }
  
  j_Clayer = which.min(Vmodel_Clayer[i,])[1]
  if(Vmodel_Clayer[i,j_Clayer]<5){
    vallejo_model$ClayerRGB[i] = citadel_layer$RGB[j_Clayer]; vallejo_model$ClayerColor[i] = citadel_layer$Color[j_Clayer]
    vallejo_model$ClayerDE[i] = Vmodel_Clayer[i,j_Clayer]
  }
  
  j_Nocturna = which.min(Vmodel_Nocturna[i,])[1]
  if(Vmodel_Nocturna[i,j_Nocturna]<5){
    vallejo_model$NocturnaRGB[i] = nocturna$RGB[j_Nocturna]; vallejo_model$NocturnaColor[i] = nocturna$Color[j_Nocturna]; vallejo_model$NocturnaCode[i] = nocturna$Code[j_Nocturna]
    vallejo_model$NocturnaDE[i] = Vmodel_Nocturna[i,j_Nocturna]
  }
  
  j_P3 = which.min(Vmodel_P3[i,])[1]
  if(Vmodel_P3[i,j_P3]<5){
    vallejo_model$P3RGB[i] = p3$RGB[j_P3]; vallejo_model$P3Color[i] = p3$Color[j_P3]; vallejo_model$P3Code[i] = p3$Code[j_P3]
    vallejo_model$P3DE[i] = Vmodel_P3[i,j_P3]
  }
  
  j_Rbones = which.min(Vmodel_Rbones[i,])[1]
  if(Vmodel_Rbones[i,j_Rbones]<5){
    vallejo_model$RbonesRGB[i] = reaper_bones$RGB[j_Rbones]; vallejo_model$RbonesColor[i] = reaper_bones$Color[j_Rbones]; vallejo_model$RbonesCode[i] = reaper_bones$Code[j_Rbones]
    vallejo_model$RbonesDE[i] = Vmodel_Rbones[i,j_Rbones]
  }
  
  j_Rcore = which.min(Vmodel_Rcore[i,])[1]
  if(Vmodel_Rcore[i,j_Rcore]<5){
    vallejo_model$RcoreRGB[i] = reaper_core$RGB[j_Rcore]; vallejo_model$RcoreColor[i] = reaper_core$Color[j_Rcore]; vallejo_model$RcoreCode[i] = reaper_core$Code[j_Rcore]
    vallejo_model$RcoreDE[i] = Vmodel_Rcore[i,j_Rcore]
  }
  
  j_Rpfinder = which.min(Vmodel_Rpfinder[i,])[1]
  if(Vmodel_Rpfinder[i,j_Rpfinder]<5){
    vallejo_model$RpfinderRGB[i] = reaper_pathfinder$RGB[j_Rpfinder]; vallejo_model$RpfinderColor[i] = reaper_pathfinder$Color[j_Rpfinder]; vallejo_model$RpfinderCode[i] = reaper_pathfinder$Code[j_Rpfinder]
    vallejo_model$RpfinderDE[i] = Vmodel_Rpfinder[i,j_Rpfinder]
  }
  
  j_Sfantasy = which.min(Vmodel_Sfantasy[i,])[1]
  if(Vmodel_Sfantasy[i,j_Sfantasy]<5){
    vallejo_model$SfantasyRGB[i] = s75_fantasy$RGB[j_Sfantasy]; vallejo_model$SfantasyColor[i] = s75_fantasy$Color[j_Sfantasy]; vallejo_model$SfantasyCode[i] = s75_fantasy$Code[j_Sfantasy]
    vallejo_model$SfantasyDE[i] = Vmodel_Sfantasy[i,j_Sfantasy]
  }
  
  j_Sscalecol = which.min(Vmodel_Sscalecol[i,])[1]
  if(Vmodel_Sscalecol[i,j_Sscalecol]<5){
    vallejo_model$SscalecolRGB[i] = s75_scalecolor$RGB[j_Sscalecol]; vallejo_model$SscalecolColor[i] = s75_scalecolor$Color[j_Sscalecol]; vallejo_model$SscalecolCode[i] = s75_scalecolor$Code[j_Sscalecol]
    vallejo_model$SscalecolDE[i] = Vmodel_Sscalecol[i,j_Sscalecol]
  }
  
  j_Swarfront = which.min(Vmodel_Swarfront[i,])[1]
  if(Vmodel_Swarfront[i,j_Swarfront]<5){
    vallejo_model$SwarfrontRGB[i] = s75_warfront$RGB[j_Swarfront]; vallejo_model$SwarfrontColor[i] = s75_warfront$Color[j_Swarfront]; vallejo_model$SwarfrontCode[i] = s75_warfront$Code[j_Swarfront]
    vallejo_model$SwarfrontDE[i] = Vmodel_Swarfront[i,j_Swarfront]
  }
  
  j_Vfantasy = which.min(Vmodel_Vfantasy[i,])[1]
  if(Vmodel_Vfantasy[i,j_Vfantasy]<5){
    vallejo_model$VfantasyRGB[i] = vallejo_fantasy$RGB[j_Vfantasy]; vallejo_model$VfantasyColor[i] = vallejo_fantasy$Color[j_Vfantasy]; vallejo_model$VfantasyCode[i] = vallejo_fantasy$Code[j_Vfantasy]
    vallejo_model$VfantasyDE[i] = Vmodel_Vfantasy[i,j_Vfantasy]
  }
  
  j_Vgame = which.min(Vmodel_Vgame[i,])[1]
  if(Vmodel_Vgame[i,j_Vgame]<5){
    vallejo_model$VgameRGB[i] = vallejo_game$RGB[j_Vgame]; vallejo_model$VgameColor[i] = vallejo_game$Color[j_Vgame]; vallejo_model$VgameCode[i] = vallejo_game$Code[j_Vgame]
    vallejo_model$VgameDE[i] = Vmodel_Vgame[i,j_Vgame]
  }
  
  j_Vmecha = which.min(Vmodel_Vmecha[i,])[1]
  if(Vmodel_Vmecha[i,j_Vmecha]<5){
    vallejo_model$VmechaRGB[i] = vallejo_mecha$RGB[j_Vmecha]; vallejo_model$VmechaColor[i] = vallejo_mecha$Color[j_Vmecha]; vallejo_model$VmechaCode[i] = vallejo_mecha$Code[j_Vmecha]
    vallejo_model$VmechaDE[i] = Vmodel_Vmecha[i,j_Vmecha]
  }
  
  # j_Vmodel = which.min(Vmodel_Vmodel[i,])[1]
  # if(Vmodel_Vmodel[i,j_Vmodel]<5){
  #   vallejo_model$VmodelRGB[i] = vallejo_model$RGB[j_Vmodel]; vallejo_model$VmodelColor[i] = vallejo_model$Color[j_Vmodel]; vallejo_model$VmodelCode[i] = vallejo_model$Code[j_Vmodel]
  #   vallejo_model$VmodelDE[i] = Vmodel_Vmodel[i,j_Vmodel]
  # }
}


index = cbind(
  vallejo_model$APnolzurDE,
  vallejo_model$APwarpaintDE,
  vallejo_model$CbaseDE,
  vallejo_model$CcontrastDE,
  vallejo_model$CdryDE,
  vallejo_model$ClayerDE,
  vallejo_model$NocturnaDE,
  vallejo_model$P3DE,
  vallejo_model$RbonesDE,
  vallejo_model$RcoreDE,
  vallejo_model$RpfinderDE,
  vallejo_model$SfantasyDE,
  vallejo_model$SscalecolDE,
  vallejo_model$SwarfrontDE,
  vallejo_model$VfantasyDE,
  vallejo_model$VgameDE,
  vallejo_model$VmechaDE
  # vallejo_model$VmodelDE
)
vallejo_model$UniqueIndex = rowSums(5-index,na.rm = T)


write.table(vallejo_model,"vallejo_model.csv",sep=",",row.names = F,na = "")




