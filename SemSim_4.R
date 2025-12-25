library(MonteCarloSEM)
library(lavaan)
library(beepr) #kodlar bitince sescikart
#yeni problem cozumu
#sim semsim revize edilen kod
#bn algoritmalari icin asagidaki kod
library(bnlearn)
# rastgele satir secmek icin asagidaki kutuphaneyi kullan
library(dplyr) 

#veri setini cekelim
library(readxl)

baslangic <- Sys.time()
besli_model_fac <- read_excel("D:/Doktora/??statistikte Monte Carlo Uygulamalar??/Data/besli_model.xlsx")

######## modelimizi belirleyelim ####
{
  model <- '
  # measurement model
    A =~ A1 + A2 + A3
    B =~ B1 + B2 + B3
    C =~ C1 + C2 + C3
    D =~ D1 + D2 + D3
    E =~ E1 + E2 + E3

    
  # regressions
    B ~ A
    C ~ B
    D ~ C
    E ~ A + D
'
}
##### Modelimizi belirledik  ###

#once mevcut veri setinden 
#1000 gozlemli 1000 farkli veri seti olusturalim ve bunlari kaydedelim
#rastgele veri setleri olustur
#eger veri seti indeks sartlarini saglamiyorsa sil
{baslangic <- Sys.time()
  i<-1
  while(i<1001){
    Data <- sample_n(besli_model_fac, 1000, replace = FALSE)
    fit <- sem(model, data = Data)
    coef <- summary(fit,standardized=TRUE)
    coef <- max(coef[["pe"]][["pvalue"]],na.rm = TRUE)
    f_meas<- fitMeasures(fit, fit.measures = c("srmr", "gfi","agfi",
                                               "cfi","nfi","nnfi","ifi", "rmsea",
                                               "chisq","df"))
    if(coef <=0.05 &
       f_meas[1] <= 0.05 & 
       f_meas[2] >= 0.95 &
       f_meas[2] <= 1 &
       f_meas[3] >= 0.95 &
       f_meas[3] <= 1 &
       f_meas[4] >= 0.95 &
       f_meas[4] <= 1 &
       f_meas[5] >= 0.95 &
       f_meas[5] <= 1 &
       f_meas[6] >= 0.95 &
       f_meas[6] <= 1 &
       f_meas[7] >= 0.95 &
       f_meas[7] <= 1 &
       f_meas[8] <= 0.05 &
       f_meas[9]/f_meas[10] < 3)
    {
      assign(paste("Data_",i,sep = ""),
             subset(Data, i==i))
      
      i <- i+1
    } else {i <- i}
  }
  bitis <- Sys.time()
  gecen_zaman <- bitis - baslangic
  gecen_zaman
}


##### BN analizi icin veri setlerinin ortalamasini alip kaydet####

for (i in 1:1000){
  variable_A <- as.data.frame((get(paste("Data_",i,sep = ""))[,1]+
                                 get(paste("Data_",i,sep = ""))[,2]+
                                 get(paste("Data_",i,sep = ""))[,3])/3,); 
  colnames(variable_A) <- c("A"); 
  
  variable_B <- as.data.frame((get(paste("Data_",i,sep = ""))[,7]+
                                 get(paste("Data_",i,sep = ""))[,8]+
                                 get(paste("Data_",i,sep = ""))[,9])/3,) 
  colnames(variable_B) <- c("B"); 
  
  variable_C <- as.data.frame((get(paste("Data_",i,sep = ""))[,10]+
                                 get(paste("Data_",i,sep = ""))[,11]+
                                 get(paste("Data_",i,sep = ""))[,12])/3,) 
  colnames(variable_C) <- c("C"); 
  variable_D <- as.data.frame((get(paste("Data_",i,sep = ""))[,13]+
                                 get(paste("Data_",i,sep = ""))[,14]+
                                 get(paste("Data_",i,sep = ""))[,15])/3,) 
  colnames(variable_D) <- c("D"); 
  variable_E <- as.data.frame((get(paste("Data_",i,sep = ""))[,4]+
                                 get(paste("Data_",i,sep = ""))[,5]+
                                 get(paste("Data_",i,sep = ""))[,6])/3,) 
  colnames(variable_E) <- c("E"); 
  
  bn_Data <- cbind.data.frame(variable_A$A,variable_B$B,variable_C$C,
                              variable_D$D,variable_E$E)
  colnames(bn_Data) <- c("A","B","C","D","E")
  assign(paste("Data_",i,"_bn",sep = ""),
         subset(bn_Data, i==i))
}



####manuel olarak bn icin liste yap####
{
  data_list <- list(Data_1_bn,
                    Data_2_bn,
                    Data_3_bn,
                    Data_4_bn,
                    Data_5_bn,
                    Data_6_bn,
                    Data_7_bn,
                    Data_8_bn,
                    Data_9_bn,
                    Data_10_bn,
                    Data_11_bn,
                    Data_12_bn,
                    Data_13_bn,
                    Data_14_bn,
                    Data_15_bn,
                    Data_16_bn,
                    Data_17_bn,
                    Data_18_bn,
                    Data_19_bn,
                    Data_20_bn,
                    Data_21_bn,
                    Data_22_bn,
                    Data_23_bn,
                    Data_24_bn,
                    Data_25_bn,
                    Data_26_bn,
                    Data_27_bn,
                    Data_28_bn,
                    Data_29_bn,
                    Data_30_bn,
                    Data_31_bn,
                    Data_32_bn,
                    Data_33_bn,
                    Data_34_bn,
                    Data_35_bn,
                    Data_36_bn,
                    Data_37_bn,
                    Data_38_bn,
                    Data_39_bn,
                    Data_40_bn,
                    Data_41_bn,
                    Data_42_bn,
                    Data_43_bn,
                    Data_44_bn,
                    Data_45_bn,
                    Data_46_bn,
                    Data_47_bn,
                    Data_48_bn,
                    Data_49_bn,
                    Data_50_bn,
                    Data_51_bn,
                    Data_52_bn,
                    Data_53_bn,
                    Data_54_bn,
                    Data_55_bn,
                    Data_56_bn,
                    Data_57_bn,
                    Data_58_bn,
                    Data_59_bn,
                    Data_60_bn,
                    Data_61_bn,
                    Data_62_bn,
                    Data_63_bn,
                    Data_64_bn,
                    Data_65_bn,
                    Data_66_bn,
                    Data_67_bn,
                    Data_68_bn,
                    Data_69_bn,
                    Data_70_bn,
                    Data_71_bn,
                    Data_72_bn,
                    Data_73_bn,
                    Data_74_bn,
                    Data_75_bn,
                    Data_76_bn,
                    Data_77_bn,
                    Data_78_bn,
                    Data_79_bn,
                    Data_80_bn,
                    Data_81_bn,
                    Data_82_bn,
                    Data_83_bn,
                    Data_84_bn,
                    Data_85_bn,
                    Data_86_bn,
                    Data_87_bn,
                    Data_88_bn,
                    Data_89_bn,
                    Data_90_bn,
                    Data_91_bn,
                    Data_92_bn,
                    Data_93_bn,
                    Data_94_bn,
                    Data_95_bn,
                    Data_96_bn,
                    Data_97_bn,
                    Data_98_bn,
                    Data_99_bn,
                    Data_100_bn,
                    Data_101_bn,
                    Data_102_bn,
                    Data_103_bn,
                    Data_104_bn,
                    Data_105_bn,
                    Data_106_bn,
                    Data_107_bn,
                    Data_108_bn,
                    Data_109_bn,
                    Data_110_bn,
                    Data_111_bn,
                    Data_112_bn,
                    Data_113_bn,
                    Data_114_bn,
                    Data_115_bn,
                    Data_116_bn,
                    Data_117_bn,
                    Data_118_bn,
                    Data_119_bn,
                    Data_120_bn,
                    Data_121_bn,
                    Data_122_bn,
                    Data_123_bn,
                    Data_124_bn,
                    Data_125_bn,
                    Data_126_bn,
                    Data_127_bn,
                    Data_128_bn,
                    Data_129_bn,
                    Data_130_bn,
                    Data_131_bn,
                    Data_132_bn,
                    Data_133_bn,
                    Data_134_bn,
                    Data_135_bn,
                    Data_136_bn,
                    Data_137_bn,
                    Data_138_bn,
                    Data_139_bn,
                    Data_140_bn,
                    Data_141_bn,
                    Data_142_bn,
                    Data_143_bn,
                    Data_144_bn,
                    Data_145_bn,
                    Data_146_bn,
                    Data_147_bn,
                    Data_148_bn,
                    Data_149_bn,
                    Data_150_bn,
                    Data_151_bn,
                    Data_152_bn,
                    Data_153_bn,
                    Data_154_bn,
                    Data_155_bn,
                    Data_156_bn,
                    Data_157_bn,
                    Data_158_bn,
                    Data_159_bn,
                    Data_160_bn,
                    Data_161_bn,
                    Data_162_bn,
                    Data_163_bn,
                    Data_164_bn,
                    Data_165_bn,
                    Data_166_bn,
                    Data_167_bn,
                    Data_168_bn,
                    Data_169_bn,
                    Data_170_bn,
                    Data_171_bn,
                    Data_172_bn,
                    Data_173_bn,
                    Data_174_bn,
                    Data_175_bn,
                    Data_176_bn,
                    Data_177_bn,
                    Data_178_bn,
                    Data_179_bn,
                    Data_180_bn,
                    Data_181_bn,
                    Data_182_bn,
                    Data_183_bn,
                    Data_184_bn,
                    Data_185_bn,
                    Data_186_bn,
                    Data_187_bn,
                    Data_188_bn,
                    Data_189_bn,
                    Data_190_bn,
                    Data_191_bn,
                    Data_192_bn,
                    Data_193_bn,
                    Data_194_bn,
                    Data_195_bn,
                    Data_196_bn,
                    Data_197_bn,
                    Data_198_bn,
                    Data_199_bn,
                    Data_200_bn,
                    Data_201_bn,
                    Data_202_bn,
                    Data_203_bn,
                    Data_204_bn,
                    Data_205_bn,
                    Data_206_bn,
                    Data_207_bn,
                    Data_208_bn,
                    Data_209_bn,
                    Data_210_bn,
                    Data_211_bn,
                    Data_212_bn,
                    Data_213_bn,
                    Data_214_bn,
                    Data_215_bn,
                    Data_216_bn,
                    Data_217_bn,
                    Data_218_bn,
                    Data_219_bn,
                    Data_220_bn,
                    Data_221_bn,
                    Data_222_bn,
                    Data_223_bn,
                    Data_224_bn,
                    Data_225_bn,
                    Data_226_bn,
                    Data_227_bn,
                    Data_228_bn,
                    Data_229_bn,
                    Data_230_bn,
                    Data_231_bn,
                    Data_232_bn,
                    Data_233_bn,
                    Data_234_bn,
                    Data_235_bn,
                    Data_236_bn,
                    Data_237_bn,
                    Data_238_bn,
                    Data_239_bn,
                    Data_240_bn,
                    Data_241_bn,
                    Data_242_bn,
                    Data_243_bn,
                    Data_244_bn,
                    Data_245_bn,
                    Data_246_bn,
                    Data_247_bn,
                    Data_248_bn,
                    Data_249_bn,
                    Data_250_bn,
                    Data_251_bn,
                    Data_252_bn,
                    Data_253_bn,
                    Data_254_bn,
                    Data_255_bn,
                    Data_256_bn,
                    Data_257_bn,
                    Data_258_bn,
                    Data_259_bn,
                    Data_260_bn,
                    Data_261_bn,
                    Data_262_bn,
                    Data_263_bn,
                    Data_264_bn,
                    Data_265_bn,
                    Data_266_bn,
                    Data_267_bn,
                    Data_268_bn,
                    Data_269_bn,
                    Data_270_bn,
                    Data_271_bn,
                    Data_272_bn,
                    Data_273_bn,
                    Data_274_bn,
                    Data_275_bn,
                    Data_276_bn,
                    Data_277_bn,
                    Data_278_bn,
                    Data_279_bn,
                    Data_280_bn,
                    Data_281_bn,
                    Data_282_bn,
                    Data_283_bn,
                    Data_284_bn,
                    Data_285_bn,
                    Data_286_bn,
                    Data_287_bn,
                    Data_288_bn,
                    Data_289_bn,
                    Data_290_bn,
                    Data_291_bn,
                    Data_292_bn,
                    Data_293_bn,
                    Data_294_bn,
                    Data_295_bn,
                    Data_296_bn,
                    Data_297_bn,
                    Data_298_bn,
                    Data_299_bn,
                    Data_300_bn,
                    Data_301_bn,
                    Data_302_bn,
                    Data_303_bn,
                    Data_304_bn,
                    Data_305_bn,
                    Data_306_bn,
                    Data_307_bn,
                    Data_308_bn,
                    Data_309_bn,
                    Data_310_bn,
                    Data_311_bn,
                    Data_312_bn,
                    Data_313_bn,
                    Data_314_bn,
                    Data_315_bn,
                    Data_316_bn,
                    Data_317_bn,
                    Data_318_bn,
                    Data_319_bn,
                    Data_320_bn,
                    Data_321_bn,
                    Data_322_bn,
                    Data_323_bn,
                    Data_324_bn,
                    Data_325_bn,
                    Data_326_bn,
                    Data_327_bn,
                    Data_328_bn,
                    Data_329_bn,
                    Data_330_bn,
                    Data_331_bn,
                    Data_332_bn,
                    Data_333_bn,
                    Data_334_bn,
                    Data_335_bn,
                    Data_336_bn,
                    Data_337_bn,
                    Data_338_bn,
                    Data_339_bn,
                    Data_340_bn,
                    Data_341_bn,
                    Data_342_bn,
                    Data_343_bn,
                    Data_344_bn,
                    Data_345_bn,
                    Data_346_bn,
                    Data_347_bn,
                    Data_348_bn,
                    Data_349_bn,
                    Data_350_bn,
                    Data_351_bn,
                    Data_352_bn,
                    Data_353_bn,
                    Data_354_bn,
                    Data_355_bn,
                    Data_356_bn,
                    Data_357_bn,
                    Data_358_bn,
                    Data_359_bn,
                    Data_360_bn,
                    Data_361_bn,
                    Data_362_bn,
                    Data_363_bn,
                    Data_364_bn,
                    Data_365_bn,
                    Data_366_bn,
                    Data_367_bn,
                    Data_368_bn,
                    Data_369_bn,
                    Data_370_bn,
                    Data_371_bn,
                    Data_372_bn,
                    Data_373_bn,
                    Data_374_bn,
                    Data_375_bn,
                    Data_376_bn,
                    Data_377_bn,
                    Data_378_bn,
                    Data_379_bn,
                    Data_380_bn,
                    Data_381_bn,
                    Data_382_bn,
                    Data_383_bn,
                    Data_384_bn,
                    Data_385_bn,
                    Data_386_bn,
                    Data_387_bn,
                    Data_388_bn,
                    Data_389_bn,
                    Data_390_bn,
                    Data_391_bn,
                    Data_392_bn,
                    Data_393_bn,
                    Data_394_bn,
                    Data_395_bn,
                    Data_396_bn,
                    Data_397_bn,
                    Data_398_bn,
                    Data_399_bn,
                    Data_400_bn,
                    Data_401_bn,
                    Data_402_bn,
                    Data_403_bn,
                    Data_404_bn,
                    Data_405_bn,
                    Data_406_bn,
                    Data_407_bn,
                    Data_408_bn,
                    Data_409_bn,
                    Data_410_bn,
                    Data_411_bn,
                    Data_412_bn,
                    Data_413_bn,
                    Data_414_bn,
                    Data_415_bn,
                    Data_416_bn,
                    Data_417_bn,
                    Data_418_bn,
                    Data_419_bn,
                    Data_420_bn,
                    Data_421_bn,
                    Data_422_bn,
                    Data_423_bn,
                    Data_424_bn,
                    Data_425_bn,
                    Data_426_bn,
                    Data_427_bn,
                    Data_428_bn,
                    Data_429_bn,
                    Data_430_bn,
                    Data_431_bn,
                    Data_432_bn,
                    Data_433_bn,
                    Data_434_bn,
                    Data_435_bn,
                    Data_436_bn,
                    Data_437_bn,
                    Data_438_bn,
                    Data_439_bn,
                    Data_440_bn,
                    Data_441_bn,
                    Data_442_bn,
                    Data_443_bn,
                    Data_444_bn,
                    Data_445_bn,
                    Data_446_bn,
                    Data_447_bn,
                    Data_448_bn,
                    Data_449_bn,
                    Data_450_bn,
                    Data_451_bn,
                    Data_452_bn,
                    Data_453_bn,
                    Data_454_bn,
                    Data_455_bn,
                    Data_456_bn,
                    Data_457_bn,
                    Data_458_bn,
                    Data_459_bn,
                    Data_460_bn,
                    Data_461_bn,
                    Data_462_bn,
                    Data_463_bn,
                    Data_464_bn,
                    Data_465_bn,
                    Data_466_bn,
                    Data_467_bn,
                    Data_468_bn,
                    Data_469_bn,
                    Data_470_bn,
                    Data_471_bn,
                    Data_472_bn,
                    Data_473_bn,
                    Data_474_bn,
                    Data_475_bn,
                    Data_476_bn,
                    Data_477_bn,
                    Data_478_bn,
                    Data_479_bn,
                    Data_480_bn,
                    Data_481_bn,
                    Data_482_bn,
                    Data_483_bn,
                    Data_484_bn,
                    Data_485_bn,
                    Data_486_bn,
                    Data_487_bn,
                    Data_488_bn,
                    Data_489_bn,
                    Data_490_bn,
                    Data_491_bn,
                    Data_492_bn,
                    Data_493_bn,
                    Data_494_bn,
                    Data_495_bn,
                    Data_496_bn,
                    Data_497_bn,
                    Data_498_bn,
                    Data_499_bn,
                    Data_500_bn,
                    Data_501_bn,
                    Data_502_bn,
                    Data_503_bn,
                    Data_504_bn,
                    Data_505_bn,
                    Data_506_bn,
                    Data_507_bn,
                    Data_508_bn,
                    Data_509_bn,
                    Data_510_bn,
                    Data_511_bn,
                    Data_512_bn,
                    Data_513_bn,
                    Data_514_bn,
                    Data_515_bn,
                    Data_516_bn,
                    Data_517_bn,
                    Data_518_bn,
                    Data_519_bn,
                    Data_520_bn,
                    Data_521_bn,
                    Data_522_bn,
                    Data_523_bn,
                    Data_524_bn,
                    Data_525_bn,
                    Data_526_bn,
                    Data_527_bn,
                    Data_528_bn,
                    Data_529_bn,
                    Data_530_bn,
                    Data_531_bn,
                    Data_532_bn,
                    Data_533_bn,
                    Data_534_bn,
                    Data_535_bn,
                    Data_536_bn,
                    Data_537_bn,
                    Data_538_bn,
                    Data_539_bn,
                    Data_540_bn,
                    Data_541_bn,
                    Data_542_bn,
                    Data_543_bn,
                    Data_544_bn,
                    Data_545_bn,
                    Data_546_bn,
                    Data_547_bn,
                    Data_548_bn,
                    Data_549_bn,
                    Data_550_bn,
                    Data_551_bn,
                    Data_552_bn,
                    Data_553_bn,
                    Data_554_bn,
                    Data_555_bn,
                    Data_556_bn,
                    Data_557_bn,
                    Data_558_bn,
                    Data_559_bn,
                    Data_560_bn,
                    Data_561_bn,
                    Data_562_bn,
                    Data_563_bn,
                    Data_564_bn,
                    Data_565_bn,
                    Data_566_bn,
                    Data_567_bn,
                    Data_568_bn,
                    Data_569_bn,
                    Data_570_bn,
                    Data_571_bn,
                    Data_572_bn,
                    Data_573_bn,
                    Data_574_bn,
                    Data_575_bn,
                    Data_576_bn,
                    Data_577_bn,
                    Data_578_bn,
                    Data_579_bn,
                    Data_580_bn,
                    Data_581_bn,
                    Data_582_bn,
                    Data_583_bn,
                    Data_584_bn,
                    Data_585_bn,
                    Data_586_bn,
                    Data_587_bn,
                    Data_588_bn,
                    Data_589_bn,
                    Data_590_bn,
                    Data_591_bn,
                    Data_592_bn,
                    Data_593_bn,
                    Data_594_bn,
                    Data_595_bn,
                    Data_596_bn,
                    Data_597_bn,
                    Data_598_bn,
                    Data_599_bn,
                    Data_600_bn,
                    Data_601_bn,
                    Data_602_bn,
                    Data_603_bn,
                    Data_604_bn,
                    Data_605_bn,
                    Data_606_bn,
                    Data_607_bn,
                    Data_608_bn,
                    Data_609_bn,
                    Data_610_bn,
                    Data_611_bn,
                    Data_612_bn,
                    Data_613_bn,
                    Data_614_bn,
                    Data_615_bn,
                    Data_616_bn,
                    Data_617_bn,
                    Data_618_bn,
                    Data_619_bn,
                    Data_620_bn,
                    Data_621_bn,
                    Data_622_bn,
                    Data_623_bn,
                    Data_624_bn,
                    Data_625_bn,
                    Data_626_bn,
                    Data_627_bn,
                    Data_628_bn,
                    Data_629_bn,
                    Data_630_bn,
                    Data_631_bn,
                    Data_632_bn,
                    Data_633_bn,
                    Data_634_bn,
                    Data_635_bn,
                    Data_636_bn,
                    Data_637_bn,
                    Data_638_bn,
                    Data_639_bn,
                    Data_640_bn,
                    Data_641_bn,
                    Data_642_bn,
                    Data_643_bn,
                    Data_644_bn,
                    Data_645_bn,
                    Data_646_bn,
                    Data_647_bn,
                    Data_648_bn,
                    Data_649_bn,
                    Data_650_bn,
                    Data_651_bn,
                    Data_652_bn,
                    Data_653_bn,
                    Data_654_bn,
                    Data_655_bn,
                    Data_656_bn,
                    Data_657_bn,
                    Data_658_bn,
                    Data_659_bn,
                    Data_660_bn,
                    Data_661_bn,
                    Data_662_bn,
                    Data_663_bn,
                    Data_664_bn,
                    Data_665_bn,
                    Data_666_bn,
                    Data_667_bn,
                    Data_668_bn,
                    Data_669_bn,
                    Data_670_bn,
                    Data_671_bn,
                    Data_672_bn,
                    Data_673_bn,
                    Data_674_bn,
                    Data_675_bn,
                    Data_676_bn,
                    Data_677_bn,
                    Data_678_bn,
                    Data_679_bn,
                    Data_680_bn,
                    Data_681_bn,
                    Data_682_bn,
                    Data_683_bn,
                    Data_684_bn,
                    Data_685_bn,
                    Data_686_bn,
                    Data_687_bn,
                    Data_688_bn,
                    Data_689_bn,
                    Data_690_bn,
                    Data_691_bn,
                    Data_692_bn,
                    Data_693_bn,
                    Data_694_bn,
                    Data_695_bn,
                    Data_696_bn,
                    Data_697_bn,
                    Data_698_bn,
                    Data_699_bn,
                    Data_700_bn,
                    Data_701_bn,
                    Data_702_bn,
                    Data_703_bn,
                    Data_704_bn,
                    Data_705_bn,
                    Data_706_bn,
                    Data_707_bn,
                    Data_708_bn,
                    Data_709_bn,
                    Data_710_bn,
                    Data_711_bn,
                    Data_712_bn,
                    Data_713_bn,
                    Data_714_bn,
                    Data_715_bn,
                    Data_716_bn,
                    Data_717_bn,
                    Data_718_bn,
                    Data_719_bn,
                    Data_720_bn,
                    Data_721_bn,
                    Data_722_bn,
                    Data_723_bn,
                    Data_724_bn,
                    Data_725_bn,
                    Data_726_bn,
                    Data_727_bn,
                    Data_728_bn,
                    Data_729_bn,
                    Data_730_bn,
                    Data_731_bn,
                    Data_732_bn,
                    Data_733_bn,
                    Data_734_bn,
                    Data_735_bn,
                    Data_736_bn,
                    Data_737_bn,
                    Data_738_bn,
                    Data_739_bn,
                    Data_740_bn,
                    Data_741_bn,
                    Data_742_bn,
                    Data_743_bn,
                    Data_744_bn,
                    Data_745_bn,
                    Data_746_bn,
                    Data_747_bn,
                    Data_748_bn,
                    Data_749_bn,
                    Data_750_bn,
                    Data_751_bn,
                    Data_752_bn,
                    Data_753_bn,
                    Data_754_bn,
                    Data_755_bn,
                    Data_756_bn,
                    Data_757_bn,
                    Data_758_bn,
                    Data_759_bn,
                    Data_760_bn,
                    Data_761_bn,
                    Data_762_bn,
                    Data_763_bn,
                    Data_764_bn,
                    Data_765_bn,
                    Data_766_bn,
                    Data_767_bn,
                    Data_768_bn,
                    Data_769_bn,
                    Data_770_bn,
                    Data_771_bn,
                    Data_772_bn,
                    Data_773_bn,
                    Data_774_bn,
                    Data_775_bn,
                    Data_776_bn,
                    Data_777_bn,
                    Data_778_bn,
                    Data_779_bn,
                    Data_780_bn,
                    Data_781_bn,
                    Data_782_bn,
                    Data_783_bn,
                    Data_784_bn,
                    Data_785_bn,
                    Data_786_bn,
                    Data_787_bn,
                    Data_788_bn,
                    Data_789_bn,
                    Data_790_bn,
                    Data_791_bn,
                    Data_792_bn,
                    Data_793_bn,
                    Data_794_bn,
                    Data_795_bn,
                    Data_796_bn,
                    Data_797_bn,
                    Data_798_bn,
                    Data_799_bn,
                    Data_800_bn,
                    Data_801_bn,
                    Data_802_bn,
                    Data_803_bn,
                    Data_804_bn,
                    Data_805_bn,
                    Data_806_bn,
                    Data_807_bn,
                    Data_808_bn,
                    Data_809_bn,
                    Data_810_bn,
                    Data_811_bn,
                    Data_812_bn,
                    Data_813_bn,
                    Data_814_bn,
                    Data_815_bn,
                    Data_816_bn,
                    Data_817_bn,
                    Data_818_bn,
                    Data_819_bn,
                    Data_820_bn,
                    Data_821_bn,
                    Data_822_bn,
                    Data_823_bn,
                    Data_824_bn,
                    Data_825_bn,
                    Data_826_bn,
                    Data_827_bn,
                    Data_828_bn,
                    Data_829_bn,
                    Data_830_bn,
                    Data_831_bn,
                    Data_832_bn,
                    Data_833_bn,
                    Data_834_bn,
                    Data_835_bn,
                    Data_836_bn,
                    Data_837_bn,
                    Data_838_bn,
                    Data_839_bn,
                    Data_840_bn,
                    Data_841_bn,
                    Data_842_bn,
                    Data_843_bn,
                    Data_844_bn,
                    Data_845_bn,
                    Data_846_bn,
                    Data_847_bn,
                    Data_848_bn,
                    Data_849_bn,
                    Data_850_bn,
                    Data_851_bn,
                    Data_852_bn,
                    Data_853_bn,
                    Data_854_bn,
                    Data_855_bn,
                    Data_856_bn,
                    Data_857_bn,
                    Data_858_bn,
                    Data_859_bn,
                    Data_860_bn,
                    Data_861_bn,
                    Data_862_bn,
                    Data_863_bn,
                    Data_864_bn,
                    Data_865_bn,
                    Data_866_bn,
                    Data_867_bn,
                    Data_868_bn,
                    Data_869_bn,
                    Data_870_bn,
                    Data_871_bn,
                    Data_872_bn,
                    Data_873_bn,
                    Data_874_bn,
                    Data_875_bn,
                    Data_876_bn,
                    Data_877_bn,
                    Data_878_bn,
                    Data_879_bn,
                    Data_880_bn,
                    Data_881_bn,
                    Data_882_bn,
                    Data_883_bn,
                    Data_884_bn,
                    Data_885_bn,
                    Data_886_bn,
                    Data_887_bn,
                    Data_888_bn,
                    Data_889_bn,
                    Data_890_bn,
                    Data_891_bn,
                    Data_892_bn,
                    Data_893_bn,
                    Data_894_bn,
                    Data_895_bn,
                    Data_896_bn,
                    Data_897_bn,
                    Data_898_bn,
                    Data_899_bn,
                    Data_900_bn,
                    Data_901_bn,
                    Data_902_bn,
                    Data_903_bn,
                    Data_904_bn,
                    Data_905_bn,
                    Data_906_bn,
                    Data_907_bn,
                    Data_908_bn,
                    Data_909_bn,
                    Data_910_bn,
                    Data_911_bn,
                    Data_912_bn,
                    Data_913_bn,
                    Data_914_bn,
                    Data_915_bn,
                    Data_916_bn,
                    Data_917_bn,
                    Data_918_bn,
                    Data_919_bn,
                    Data_920_bn,
                    Data_921_bn,
                    Data_922_bn,
                    Data_923_bn,
                    Data_924_bn,
                    Data_925_bn,
                    Data_926_bn,
                    Data_927_bn,
                    Data_928_bn,
                    Data_929_bn,
                    Data_930_bn,
                    Data_931_bn,
                    Data_932_bn,
                    Data_933_bn,
                    Data_934_bn,
                    Data_935_bn,
                    Data_936_bn,
                    Data_937_bn,
                    Data_938_bn,
                    Data_939_bn,
                    Data_940_bn,
                    Data_941_bn,
                    Data_942_bn,
                    Data_943_bn,
                    Data_944_bn,
                    Data_945_bn,
                    Data_946_bn,
                    Data_947_bn,
                    Data_948_bn,
                    Data_949_bn,
                    Data_950_bn,
                    Data_951_bn,
                    Data_952_bn,
                    Data_953_bn,
                    Data_954_bn,
                    Data_955_bn,
                    Data_956_bn,
                    Data_957_bn,
                    Data_958_bn,
                    Data_959_bn,
                    Data_960_bn,
                    Data_961_bn,
                    Data_962_bn,
                    Data_963_bn,
                    Data_964_bn,
                    Data_965_bn,
                    Data_966_bn,
                    Data_967_bn,
                    Data_968_bn,
                    Data_969_bn,
                    Data_970_bn,
                    Data_971_bn,
                    Data_972_bn,
                    Data_973_bn,
                    Data_974_bn,
                    Data_975_bn,
                    Data_976_bn,
                    Data_977_bn,
                    Data_978_bn,
                    Data_979_bn,
                    Data_980_bn,
                    Data_981_bn,
                    Data_982_bn,
                    Data_983_bn,
                    Data_984_bn,
                    Data_985_bn,
                    Data_986_bn,
                    Data_987_bn,
                    Data_988_bn,
                    Data_989_bn,
                    Data_990_bn,
                    Data_991_bn,
                    Data_992_bn,
                    Data_993_bn,
                    Data_994_bn,
                    Data_995_bn,
                    Data_996_bn,
                    Data_997_bn,
                    Data_998_bn,
                    Data_999_bn,
                    Data_1000_bn)
  
}

#tek tek olan bn datalari sil. elimizde sadece list kalsin
{
  remove(Data_1_bn)
  remove(Data_2_bn)
  remove(Data_3_bn)
  remove(Data_4_bn)
  remove(Data_5_bn)
  remove(Data_6_bn)
  remove(Data_7_bn)
  remove(Data_8_bn)
  remove(Data_9_bn)
  remove(Data_10_bn)
  remove(Data_11_bn)
  remove(Data_12_bn)
  remove(Data_13_bn)
  remove(Data_14_bn)
  remove(Data_15_bn)
  remove(Data_16_bn)
  remove(Data_17_bn)
  remove(Data_18_bn)
  remove(Data_19_bn)
  remove(Data_20_bn)
  remove(Data_21_bn)
  remove(Data_22_bn)
  remove(Data_23_bn)
  remove(Data_24_bn)
  remove(Data_25_bn)
  remove(Data_26_bn)
  remove(Data_27_bn)
  remove(Data_28_bn)
  remove(Data_29_bn)
  remove(Data_30_bn)
  remove(Data_31_bn)
  remove(Data_32_bn)
  remove(Data_33_bn)
  remove(Data_34_bn)
  remove(Data_35_bn)
  remove(Data_36_bn)
  remove(Data_37_bn)
  remove(Data_38_bn)
  remove(Data_39_bn)
  remove(Data_40_bn)
  remove(Data_41_bn)
  remove(Data_42_bn)
  remove(Data_43_bn)
  remove(Data_44_bn)
  remove(Data_45_bn)
  remove(Data_46_bn)
  remove(Data_47_bn)
  remove(Data_48_bn)
  remove(Data_49_bn)
  remove(Data_50_bn)
  remove(Data_51_bn)
  remove(Data_52_bn)
  remove(Data_53_bn)
  remove(Data_54_bn)
  remove(Data_55_bn)
  remove(Data_56_bn)
  remove(Data_57_bn)
  remove(Data_58_bn)
  remove(Data_59_bn)
  remove(Data_60_bn)
  remove(Data_61_bn)
  remove(Data_62_bn)
  remove(Data_63_bn)
  remove(Data_64_bn)
  remove(Data_65_bn)
  remove(Data_66_bn)
  remove(Data_67_bn)
  remove(Data_68_bn)
  remove(Data_69_bn)
  remove(Data_70_bn)
  remove(Data_71_bn)
  remove(Data_72_bn)
  remove(Data_73_bn)
  remove(Data_74_bn)
  remove(Data_75_bn)
  remove(Data_76_bn)
  remove(Data_77_bn)
  remove(Data_78_bn)
  remove(Data_79_bn)
  remove(Data_80_bn)
  remove(Data_81_bn)
  remove(Data_82_bn)
  remove(Data_83_bn)
  remove(Data_84_bn)
  remove(Data_85_bn)
  remove(Data_86_bn)
  remove(Data_87_bn)
  remove(Data_88_bn)
  remove(Data_89_bn)
  remove(Data_90_bn)
  remove(Data_91_bn)
  remove(Data_92_bn)
  remove(Data_93_bn)
  remove(Data_94_bn)
  remove(Data_95_bn)
  remove(Data_96_bn)
  remove(Data_97_bn)
  remove(Data_98_bn)
  remove(Data_99_bn)
  remove(Data_100_bn)
  remove(Data_101_bn)
  remove(Data_102_bn)
  remove(Data_103_bn)
  remove(Data_104_bn)
  remove(Data_105_bn)
  remove(Data_106_bn)
  remove(Data_107_bn)
  remove(Data_108_bn)
  remove(Data_109_bn)
  remove(Data_110_bn)
  remove(Data_111_bn)
  remove(Data_112_bn)
  remove(Data_113_bn)
  remove(Data_114_bn)
  remove(Data_115_bn)
  remove(Data_116_bn)
  remove(Data_117_bn)
  remove(Data_118_bn)
  remove(Data_119_bn)
  remove(Data_120_bn)
  remove(Data_121_bn)
  remove(Data_122_bn)
  remove(Data_123_bn)
  remove(Data_124_bn)
  remove(Data_125_bn)
  remove(Data_126_bn)
  remove(Data_127_bn)
  remove(Data_128_bn)
  remove(Data_129_bn)
  remove(Data_130_bn)
  remove(Data_131_bn)
  remove(Data_132_bn)
  remove(Data_133_bn)
  remove(Data_134_bn)
  remove(Data_135_bn)
  remove(Data_136_bn)
  remove(Data_137_bn)
  remove(Data_138_bn)
  remove(Data_139_bn)
  remove(Data_140_bn)
  remove(Data_141_bn)
  remove(Data_142_bn)
  remove(Data_143_bn)
  remove(Data_144_bn)
  remove(Data_145_bn)
  remove(Data_146_bn)
  remove(Data_147_bn)
  remove(Data_148_bn)
  remove(Data_149_bn)
  remove(Data_150_bn)
  remove(Data_151_bn)
  remove(Data_152_bn)
  remove(Data_153_bn)
  remove(Data_154_bn)
  remove(Data_155_bn)
  remove(Data_156_bn)
  remove(Data_157_bn)
  remove(Data_158_bn)
  remove(Data_159_bn)
  remove(Data_160_bn)
  remove(Data_161_bn)
  remove(Data_162_bn)
  remove(Data_163_bn)
  remove(Data_164_bn)
  remove(Data_165_bn)
  remove(Data_166_bn)
  remove(Data_167_bn)
  remove(Data_168_bn)
  remove(Data_169_bn)
  remove(Data_170_bn)
  remove(Data_171_bn)
  remove(Data_172_bn)
  remove(Data_173_bn)
  remove(Data_174_bn)
  remove(Data_175_bn)
  remove(Data_176_bn)
  remove(Data_177_bn)
  remove(Data_178_bn)
  remove(Data_179_bn)
  remove(Data_180_bn)
  remove(Data_181_bn)
  remove(Data_182_bn)
  remove(Data_183_bn)
  remove(Data_184_bn)
  remove(Data_185_bn)
  remove(Data_186_bn)
  remove(Data_187_bn)
  remove(Data_188_bn)
  remove(Data_189_bn)
  remove(Data_190_bn)
  remove(Data_191_bn)
  remove(Data_192_bn)
  remove(Data_193_bn)
  remove(Data_194_bn)
  remove(Data_195_bn)
  remove(Data_196_bn)
  remove(Data_197_bn)
  remove(Data_198_bn)
  remove(Data_199_bn)
  remove(Data_200_bn)
  remove(Data_201_bn)
  remove(Data_202_bn)
  remove(Data_203_bn)
  remove(Data_204_bn)
  remove(Data_205_bn)
  remove(Data_206_bn)
  remove(Data_207_bn)
  remove(Data_208_bn)
  remove(Data_209_bn)
  remove(Data_210_bn)
  remove(Data_211_bn)
  remove(Data_212_bn)
  remove(Data_213_bn)
  remove(Data_214_bn)
  remove(Data_215_bn)
  remove(Data_216_bn)
  remove(Data_217_bn)
  remove(Data_218_bn)
  remove(Data_219_bn)
  remove(Data_220_bn)
  remove(Data_221_bn)
  remove(Data_222_bn)
  remove(Data_223_bn)
  remove(Data_224_bn)
  remove(Data_225_bn)
  remove(Data_226_bn)
  remove(Data_227_bn)
  remove(Data_228_bn)
  remove(Data_229_bn)
  remove(Data_230_bn)
  remove(Data_231_bn)
  remove(Data_232_bn)
  remove(Data_233_bn)
  remove(Data_234_bn)
  remove(Data_235_bn)
  remove(Data_236_bn)
  remove(Data_237_bn)
  remove(Data_238_bn)
  remove(Data_239_bn)
  remove(Data_240_bn)
  remove(Data_241_bn)
  remove(Data_242_bn)
  remove(Data_243_bn)
  remove(Data_244_bn)
  remove(Data_245_bn)
  remove(Data_246_bn)
  remove(Data_247_bn)
  remove(Data_248_bn)
  remove(Data_249_bn)
  remove(Data_250_bn)
  remove(Data_251_bn)
  remove(Data_252_bn)
  remove(Data_253_bn)
  remove(Data_254_bn)
  remove(Data_255_bn)
  remove(Data_256_bn)
  remove(Data_257_bn)
  remove(Data_258_bn)
  remove(Data_259_bn)
  remove(Data_260_bn)
  remove(Data_261_bn)
  remove(Data_262_bn)
  remove(Data_263_bn)
  remove(Data_264_bn)
  remove(Data_265_bn)
  remove(Data_266_bn)
  remove(Data_267_bn)
  remove(Data_268_bn)
  remove(Data_269_bn)
  remove(Data_270_bn)
  remove(Data_271_bn)
  remove(Data_272_bn)
  remove(Data_273_bn)
  remove(Data_274_bn)
  remove(Data_275_bn)
  remove(Data_276_bn)
  remove(Data_277_bn)
  remove(Data_278_bn)
  remove(Data_279_bn)
  remove(Data_280_bn)
  remove(Data_281_bn)
  remove(Data_282_bn)
  remove(Data_283_bn)
  remove(Data_284_bn)
  remove(Data_285_bn)
  remove(Data_286_bn)
  remove(Data_287_bn)
  remove(Data_288_bn)
  remove(Data_289_bn)
  remove(Data_290_bn)
  remove(Data_291_bn)
  remove(Data_292_bn)
  remove(Data_293_bn)
  remove(Data_294_bn)
  remove(Data_295_bn)
  remove(Data_296_bn)
  remove(Data_297_bn)
  remove(Data_298_bn)
  remove(Data_299_bn)
  remove(Data_300_bn)
  remove(Data_301_bn)
  remove(Data_302_bn)
  remove(Data_303_bn)
  remove(Data_304_bn)
  remove(Data_305_bn)
  remove(Data_306_bn)
  remove(Data_307_bn)
  remove(Data_308_bn)
  remove(Data_309_bn)
  remove(Data_310_bn)
  remove(Data_311_bn)
  remove(Data_312_bn)
  remove(Data_313_bn)
  remove(Data_314_bn)
  remove(Data_315_bn)
  remove(Data_316_bn)
  remove(Data_317_bn)
  remove(Data_318_bn)
  remove(Data_319_bn)
  remove(Data_320_bn)
  remove(Data_321_bn)
  remove(Data_322_bn)
  remove(Data_323_bn)
  remove(Data_324_bn)
  remove(Data_325_bn)
  remove(Data_326_bn)
  remove(Data_327_bn)
  remove(Data_328_bn)
  remove(Data_329_bn)
  remove(Data_330_bn)
  remove(Data_331_bn)
  remove(Data_332_bn)
  remove(Data_333_bn)
  remove(Data_334_bn)
  remove(Data_335_bn)
  remove(Data_336_bn)
  remove(Data_337_bn)
  remove(Data_338_bn)
  remove(Data_339_bn)
  remove(Data_340_bn)
  remove(Data_341_bn)
  remove(Data_342_bn)
  remove(Data_343_bn)
  remove(Data_344_bn)
  remove(Data_345_bn)
  remove(Data_346_bn)
  remove(Data_347_bn)
  remove(Data_348_bn)
  remove(Data_349_bn)
  remove(Data_350_bn)
  remove(Data_351_bn)
  remove(Data_352_bn)
  remove(Data_353_bn)
  remove(Data_354_bn)
  remove(Data_355_bn)
  remove(Data_356_bn)
  remove(Data_357_bn)
  remove(Data_358_bn)
  remove(Data_359_bn)
  remove(Data_360_bn)
  remove(Data_361_bn)
  remove(Data_362_bn)
  remove(Data_363_bn)
  remove(Data_364_bn)
  remove(Data_365_bn)
  remove(Data_366_bn)
  remove(Data_367_bn)
  remove(Data_368_bn)
  remove(Data_369_bn)
  remove(Data_370_bn)
  remove(Data_371_bn)
  remove(Data_372_bn)
  remove(Data_373_bn)
  remove(Data_374_bn)
  remove(Data_375_bn)
  remove(Data_376_bn)
  remove(Data_377_bn)
  remove(Data_378_bn)
  remove(Data_379_bn)
  remove(Data_380_bn)
  remove(Data_381_bn)
  remove(Data_382_bn)
  remove(Data_383_bn)
  remove(Data_384_bn)
  remove(Data_385_bn)
  remove(Data_386_bn)
  remove(Data_387_bn)
  remove(Data_388_bn)
  remove(Data_389_bn)
  remove(Data_390_bn)
  remove(Data_391_bn)
  remove(Data_392_bn)
  remove(Data_393_bn)
  remove(Data_394_bn)
  remove(Data_395_bn)
  remove(Data_396_bn)
  remove(Data_397_bn)
  remove(Data_398_bn)
  remove(Data_399_bn)
  remove(Data_400_bn)
  remove(Data_401_bn)
  remove(Data_402_bn)
  remove(Data_403_bn)
  remove(Data_404_bn)
  remove(Data_405_bn)
  remove(Data_406_bn)
  remove(Data_407_bn)
  remove(Data_408_bn)
  remove(Data_409_bn)
  remove(Data_410_bn)
  remove(Data_411_bn)
  remove(Data_412_bn)
  remove(Data_413_bn)
  remove(Data_414_bn)
  remove(Data_415_bn)
  remove(Data_416_bn)
  remove(Data_417_bn)
  remove(Data_418_bn)
  remove(Data_419_bn)
  remove(Data_420_bn)
  remove(Data_421_bn)
  remove(Data_422_bn)
  remove(Data_423_bn)
  remove(Data_424_bn)
  remove(Data_425_bn)
  remove(Data_426_bn)
  remove(Data_427_bn)
  remove(Data_428_bn)
  remove(Data_429_bn)
  remove(Data_430_bn)
  remove(Data_431_bn)
  remove(Data_432_bn)
  remove(Data_433_bn)
  remove(Data_434_bn)
  remove(Data_435_bn)
  remove(Data_436_bn)
  remove(Data_437_bn)
  remove(Data_438_bn)
  remove(Data_439_bn)
  remove(Data_440_bn)
  remove(Data_441_bn)
  remove(Data_442_bn)
  remove(Data_443_bn)
  remove(Data_444_bn)
  remove(Data_445_bn)
  remove(Data_446_bn)
  remove(Data_447_bn)
  remove(Data_448_bn)
  remove(Data_449_bn)
  remove(Data_450_bn)
  remove(Data_451_bn)
  remove(Data_452_bn)
  remove(Data_453_bn)
  remove(Data_454_bn)
  remove(Data_455_bn)
  remove(Data_456_bn)
  remove(Data_457_bn)
  remove(Data_458_bn)
  remove(Data_459_bn)
  remove(Data_460_bn)
  remove(Data_461_bn)
  remove(Data_462_bn)
  remove(Data_463_bn)
  remove(Data_464_bn)
  remove(Data_465_bn)
  remove(Data_466_bn)
  remove(Data_467_bn)
  remove(Data_468_bn)
  remove(Data_469_bn)
  remove(Data_470_bn)
  remove(Data_471_bn)
  remove(Data_472_bn)
  remove(Data_473_bn)
  remove(Data_474_bn)
  remove(Data_475_bn)
  remove(Data_476_bn)
  remove(Data_477_bn)
  remove(Data_478_bn)
  remove(Data_479_bn)
  remove(Data_480_bn)
  remove(Data_481_bn)
  remove(Data_482_bn)
  remove(Data_483_bn)
  remove(Data_484_bn)
  remove(Data_485_bn)
  remove(Data_486_bn)
  remove(Data_487_bn)
  remove(Data_488_bn)
  remove(Data_489_bn)
  remove(Data_490_bn)
  remove(Data_491_bn)
  remove(Data_492_bn)
  remove(Data_493_bn)
  remove(Data_494_bn)
  remove(Data_495_bn)
  remove(Data_496_bn)
  remove(Data_497_bn)
  remove(Data_498_bn)
  remove(Data_499_bn)
  remove(Data_500_bn)
  remove(Data_501_bn)
  remove(Data_502_bn)
  remove(Data_503_bn)
  remove(Data_504_bn)
  remove(Data_505_bn)
  remove(Data_506_bn)
  remove(Data_507_bn)
  remove(Data_508_bn)
  remove(Data_509_bn)
  remove(Data_510_bn)
  remove(Data_511_bn)
  remove(Data_512_bn)
  remove(Data_513_bn)
  remove(Data_514_bn)
  remove(Data_515_bn)
  remove(Data_516_bn)
  remove(Data_517_bn)
  remove(Data_518_bn)
  remove(Data_519_bn)
  remove(Data_520_bn)
  remove(Data_521_bn)
  remove(Data_522_bn)
  remove(Data_523_bn)
  remove(Data_524_bn)
  remove(Data_525_bn)
  remove(Data_526_bn)
  remove(Data_527_bn)
  remove(Data_528_bn)
  remove(Data_529_bn)
  remove(Data_530_bn)
  remove(Data_531_bn)
  remove(Data_532_bn)
  remove(Data_533_bn)
  remove(Data_534_bn)
  remove(Data_535_bn)
  remove(Data_536_bn)
  remove(Data_537_bn)
  remove(Data_538_bn)
  remove(Data_539_bn)
  remove(Data_540_bn)
  remove(Data_541_bn)
  remove(Data_542_bn)
  remove(Data_543_bn)
  remove(Data_544_bn)
  remove(Data_545_bn)
  remove(Data_546_bn)
  remove(Data_547_bn)
  remove(Data_548_bn)
  remove(Data_549_bn)
  remove(Data_550_bn)
  remove(Data_551_bn)
  remove(Data_552_bn)
  remove(Data_553_bn)
  remove(Data_554_bn)
  remove(Data_555_bn)
  remove(Data_556_bn)
  remove(Data_557_bn)
  remove(Data_558_bn)
  remove(Data_559_bn)
  remove(Data_560_bn)
  remove(Data_561_bn)
  remove(Data_562_bn)
  remove(Data_563_bn)
  remove(Data_564_bn)
  remove(Data_565_bn)
  remove(Data_566_bn)
  remove(Data_567_bn)
  remove(Data_568_bn)
  remove(Data_569_bn)
  remove(Data_570_bn)
  remove(Data_571_bn)
  remove(Data_572_bn)
  remove(Data_573_bn)
  remove(Data_574_bn)
  remove(Data_575_bn)
  remove(Data_576_bn)
  remove(Data_577_bn)
  remove(Data_578_bn)
  remove(Data_579_bn)
  remove(Data_580_bn)
  remove(Data_581_bn)
  remove(Data_582_bn)
  remove(Data_583_bn)
  remove(Data_584_bn)
  remove(Data_585_bn)
  remove(Data_586_bn)
  remove(Data_587_bn)
  remove(Data_588_bn)
  remove(Data_589_bn)
  remove(Data_590_bn)
  remove(Data_591_bn)
  remove(Data_592_bn)
  remove(Data_593_bn)
  remove(Data_594_bn)
  remove(Data_595_bn)
  remove(Data_596_bn)
  remove(Data_597_bn)
  remove(Data_598_bn)
  remove(Data_599_bn)
  remove(Data_600_bn)
  remove(Data_601_bn)
  remove(Data_602_bn)
  remove(Data_603_bn)
  remove(Data_604_bn)
  remove(Data_605_bn)
  remove(Data_606_bn)
  remove(Data_607_bn)
  remove(Data_608_bn)
  remove(Data_609_bn)
  remove(Data_610_bn)
  remove(Data_611_bn)
  remove(Data_612_bn)
  remove(Data_613_bn)
  remove(Data_614_bn)
  remove(Data_615_bn)
  remove(Data_616_bn)
  remove(Data_617_bn)
  remove(Data_618_bn)
  remove(Data_619_bn)
  remove(Data_620_bn)
  remove(Data_621_bn)
  remove(Data_622_bn)
  remove(Data_623_bn)
  remove(Data_624_bn)
  remove(Data_625_bn)
  remove(Data_626_bn)
  remove(Data_627_bn)
  remove(Data_628_bn)
  remove(Data_629_bn)
  remove(Data_630_bn)
  remove(Data_631_bn)
  remove(Data_632_bn)
  remove(Data_633_bn)
  remove(Data_634_bn)
  remove(Data_635_bn)
  remove(Data_636_bn)
  remove(Data_637_bn)
  remove(Data_638_bn)
  remove(Data_639_bn)
  remove(Data_640_bn)
  remove(Data_641_bn)
  remove(Data_642_bn)
  remove(Data_643_bn)
  remove(Data_644_bn)
  remove(Data_645_bn)
  remove(Data_646_bn)
  remove(Data_647_bn)
  remove(Data_648_bn)
  remove(Data_649_bn)
  remove(Data_650_bn)
  remove(Data_651_bn)
  remove(Data_652_bn)
  remove(Data_653_bn)
  remove(Data_654_bn)
  remove(Data_655_bn)
  remove(Data_656_bn)
  remove(Data_657_bn)
  remove(Data_658_bn)
  remove(Data_659_bn)
  remove(Data_660_bn)
  remove(Data_661_bn)
  remove(Data_662_bn)
  remove(Data_663_bn)
  remove(Data_664_bn)
  remove(Data_665_bn)
  remove(Data_666_bn)
  remove(Data_667_bn)
  remove(Data_668_bn)
  remove(Data_669_bn)
  remove(Data_670_bn)
  remove(Data_671_bn)
  remove(Data_672_bn)
  remove(Data_673_bn)
  remove(Data_674_bn)
  remove(Data_675_bn)
  remove(Data_676_bn)
  remove(Data_677_bn)
  remove(Data_678_bn)
  remove(Data_679_bn)
  remove(Data_680_bn)
  remove(Data_681_bn)
  remove(Data_682_bn)
  remove(Data_683_bn)
  remove(Data_684_bn)
  remove(Data_685_bn)
  remove(Data_686_bn)
  remove(Data_687_bn)
  remove(Data_688_bn)
  remove(Data_689_bn)
  remove(Data_690_bn)
  remove(Data_691_bn)
  remove(Data_692_bn)
  remove(Data_693_bn)
  remove(Data_694_bn)
  remove(Data_695_bn)
  remove(Data_696_bn)
  remove(Data_697_bn)
  remove(Data_698_bn)
  remove(Data_699_bn)
  remove(Data_700_bn)
  remove(Data_701_bn)
  remove(Data_702_bn)
  remove(Data_703_bn)
  remove(Data_704_bn)
  remove(Data_705_bn)
  remove(Data_706_bn)
  remove(Data_707_bn)
  remove(Data_708_bn)
  remove(Data_709_bn)
  remove(Data_710_bn)
  remove(Data_711_bn)
  remove(Data_712_bn)
  remove(Data_713_bn)
  remove(Data_714_bn)
  remove(Data_715_bn)
  remove(Data_716_bn)
  remove(Data_717_bn)
  remove(Data_718_bn)
  remove(Data_719_bn)
  remove(Data_720_bn)
  remove(Data_721_bn)
  remove(Data_722_bn)
  remove(Data_723_bn)
  remove(Data_724_bn)
  remove(Data_725_bn)
  remove(Data_726_bn)
  remove(Data_727_bn)
  remove(Data_728_bn)
  remove(Data_729_bn)
  remove(Data_730_bn)
  remove(Data_731_bn)
  remove(Data_732_bn)
  remove(Data_733_bn)
  remove(Data_734_bn)
  remove(Data_735_bn)
  remove(Data_736_bn)
  remove(Data_737_bn)
  remove(Data_738_bn)
  remove(Data_739_bn)
  remove(Data_740_bn)
  remove(Data_741_bn)
  remove(Data_742_bn)
  remove(Data_743_bn)
  remove(Data_744_bn)
  remove(Data_745_bn)
  remove(Data_746_bn)
  remove(Data_747_bn)
  remove(Data_748_bn)
  remove(Data_749_bn)
  remove(Data_750_bn)
  remove(Data_751_bn)
  remove(Data_752_bn)
  remove(Data_753_bn)
  remove(Data_754_bn)
  remove(Data_755_bn)
  remove(Data_756_bn)
  remove(Data_757_bn)
  remove(Data_758_bn)
  remove(Data_759_bn)
  remove(Data_760_bn)
  remove(Data_761_bn)
  remove(Data_762_bn)
  remove(Data_763_bn)
  remove(Data_764_bn)
  remove(Data_765_bn)
  remove(Data_766_bn)
  remove(Data_767_bn)
  remove(Data_768_bn)
  remove(Data_769_bn)
  remove(Data_770_bn)
  remove(Data_771_bn)
  remove(Data_772_bn)
  remove(Data_773_bn)
  remove(Data_774_bn)
  remove(Data_775_bn)
  remove(Data_776_bn)
  remove(Data_777_bn)
  remove(Data_778_bn)
  remove(Data_779_bn)
  remove(Data_780_bn)
  remove(Data_781_bn)
  remove(Data_782_bn)
  remove(Data_783_bn)
  remove(Data_784_bn)
  remove(Data_785_bn)
  remove(Data_786_bn)
  remove(Data_787_bn)
  remove(Data_788_bn)
  remove(Data_789_bn)
  remove(Data_790_bn)
  remove(Data_791_bn)
  remove(Data_792_bn)
  remove(Data_793_bn)
  remove(Data_794_bn)
  remove(Data_795_bn)
  remove(Data_796_bn)
  remove(Data_797_bn)
  remove(Data_798_bn)
  remove(Data_799_bn)
  remove(Data_800_bn)
  remove(Data_801_bn)
  remove(Data_802_bn)
  remove(Data_803_bn)
  remove(Data_804_bn)
  remove(Data_805_bn)
  remove(Data_806_bn)
  remove(Data_807_bn)
  remove(Data_808_bn)
  remove(Data_809_bn)
  remove(Data_810_bn)
  remove(Data_811_bn)
  remove(Data_812_bn)
  remove(Data_813_bn)
  remove(Data_814_bn)
  remove(Data_815_bn)
  remove(Data_816_bn)
  remove(Data_817_bn)
  remove(Data_818_bn)
  remove(Data_819_bn)
  remove(Data_820_bn)
  remove(Data_821_bn)
  remove(Data_822_bn)
  remove(Data_823_bn)
  remove(Data_824_bn)
  remove(Data_825_bn)
  remove(Data_826_bn)
  remove(Data_827_bn)
  remove(Data_828_bn)
  remove(Data_829_bn)
  remove(Data_830_bn)
  remove(Data_831_bn)
  remove(Data_832_bn)
  remove(Data_833_bn)
  remove(Data_834_bn)
  remove(Data_835_bn)
  remove(Data_836_bn)
  remove(Data_837_bn)
  remove(Data_838_bn)
  remove(Data_839_bn)
  remove(Data_840_bn)
  remove(Data_841_bn)
  remove(Data_842_bn)
  remove(Data_843_bn)
  remove(Data_844_bn)
  remove(Data_845_bn)
  remove(Data_846_bn)
  remove(Data_847_bn)
  remove(Data_848_bn)
  remove(Data_849_bn)
  remove(Data_850_bn)
  remove(Data_851_bn)
  remove(Data_852_bn)
  remove(Data_853_bn)
  remove(Data_854_bn)
  remove(Data_855_bn)
  remove(Data_856_bn)
  remove(Data_857_bn)
  remove(Data_858_bn)
  remove(Data_859_bn)
  remove(Data_860_bn)
  remove(Data_861_bn)
  remove(Data_862_bn)
  remove(Data_863_bn)
  remove(Data_864_bn)
  remove(Data_865_bn)
  remove(Data_866_bn)
  remove(Data_867_bn)
  remove(Data_868_bn)
  remove(Data_869_bn)
  remove(Data_870_bn)
  remove(Data_871_bn)
  remove(Data_872_bn)
  remove(Data_873_bn)
  remove(Data_874_bn)
  remove(Data_875_bn)
  remove(Data_876_bn)
  remove(Data_877_bn)
  remove(Data_878_bn)
  remove(Data_879_bn)
  remove(Data_880_bn)
  remove(Data_881_bn)
  remove(Data_882_bn)
  remove(Data_883_bn)
  remove(Data_884_bn)
  remove(Data_885_bn)
  remove(Data_886_bn)
  remove(Data_887_bn)
  remove(Data_888_bn)
  remove(Data_889_bn)
  remove(Data_890_bn)
  remove(Data_891_bn)
  remove(Data_892_bn)
  remove(Data_893_bn)
  remove(Data_894_bn)
  remove(Data_895_bn)
  remove(Data_896_bn)
  remove(Data_897_bn)
  remove(Data_898_bn)
  remove(Data_899_bn)
  remove(Data_900_bn)
  remove(Data_901_bn)
  remove(Data_902_bn)
  remove(Data_903_bn)
  remove(Data_904_bn)
  remove(Data_905_bn)
  remove(Data_906_bn)
  remove(Data_907_bn)
  remove(Data_908_bn)
  remove(Data_909_bn)
  remove(Data_910_bn)
  remove(Data_911_bn)
  remove(Data_912_bn)
  remove(Data_913_bn)
  remove(Data_914_bn)
  remove(Data_915_bn)
  remove(Data_916_bn)
  remove(Data_917_bn)
  remove(Data_918_bn)
  remove(Data_919_bn)
  remove(Data_920_bn)
  remove(Data_921_bn)
  remove(Data_922_bn)
  remove(Data_923_bn)
  remove(Data_924_bn)
  remove(Data_925_bn)
  remove(Data_926_bn)
  remove(Data_927_bn)
  remove(Data_928_bn)
  remove(Data_929_bn)
  remove(Data_930_bn)
  remove(Data_931_bn)
  remove(Data_932_bn)
  remove(Data_933_bn)
  remove(Data_934_bn)
  remove(Data_935_bn)
  remove(Data_936_bn)
  remove(Data_937_bn)
  remove(Data_938_bn)
  remove(Data_939_bn)
  remove(Data_940_bn)
  remove(Data_941_bn)
  remove(Data_942_bn)
  remove(Data_943_bn)
  remove(Data_944_bn)
  remove(Data_945_bn)
  remove(Data_946_bn)
  remove(Data_947_bn)
  remove(Data_948_bn)
  remove(Data_949_bn)
  remove(Data_950_bn)
  remove(Data_951_bn)
  remove(Data_952_bn)
  remove(Data_953_bn)
  remove(Data_954_bn)
  remove(Data_955_bn)
  remove(Data_956_bn)
  remove(Data_957_bn)
  remove(Data_958_bn)
  remove(Data_959_bn)
  remove(Data_960_bn)
  remove(Data_961_bn)
  remove(Data_962_bn)
  remove(Data_963_bn)
  remove(Data_964_bn)
  remove(Data_965_bn)
  remove(Data_966_bn)
  remove(Data_967_bn)
  remove(Data_968_bn)
  remove(Data_969_bn)
  remove(Data_970_bn)
  remove(Data_971_bn)
  remove(Data_972_bn)
  remove(Data_973_bn)
  remove(Data_974_bn)
  remove(Data_975_bn)
  remove(Data_976_bn)
  remove(Data_977_bn)
  remove(Data_978_bn)
  remove(Data_979_bn)
  remove(Data_980_bn)
  remove(Data_981_bn)
  remove(Data_982_bn)
  remove(Data_983_bn)
  remove(Data_984_bn)
  remove(Data_985_bn)
  remove(Data_986_bn)
  remove(Data_987_bn)
  remove(Data_988_bn)
  remove(Data_989_bn)
  remove(Data_990_bn)
  remove(Data_991_bn)
  remove(Data_992_bn)
  remove(Data_993_bn)
  remove(Data_994_bn)
  remove(Data_995_bn)
  remove(Data_996_bn)
  remove(Data_997_bn)
  remove(Data_998_bn)
  remove(Data_999_bn)
  remove(Data_1000_bn)
  
}

##### orijinal (bn olmayan) veri setlerini bir listede birlestir####
{
  ind_data_list <- list(Data_1,
                        Data_2,
                        Data_3,
                        Data_4,
                        Data_5,
                        Data_6,
                        Data_7,
                        Data_8,
                        Data_9,
                        Data_10,
                        Data_11,
                        Data_12,
                        Data_13,
                        Data_14,
                        Data_15,
                        Data_16,
                        Data_17,
                        Data_18,
                        Data_19,
                        Data_20,
                        Data_21,
                        Data_22,
                        Data_23,
                        Data_24,
                        Data_25,
                        Data_26,
                        Data_27,
                        Data_28,
                        Data_29,
                        Data_30,
                        Data_31,
                        Data_32,
                        Data_33,
                        Data_34,
                        Data_35,
                        Data_36,
                        Data_37,
                        Data_38,
                        Data_39,
                        Data_40,
                        Data_41,
                        Data_42,
                        Data_43,
                        Data_44,
                        Data_45,
                        Data_46,
                        Data_47,
                        Data_48,
                        Data_49,
                        Data_50,
                        Data_51,
                        Data_52,
                        Data_53,
                        Data_54,
                        Data_55,
                        Data_56,
                        Data_57,
                        Data_58,
                        Data_59,
                        Data_60,
                        Data_61,
                        Data_62,
                        Data_63,
                        Data_64,
                        Data_65,
                        Data_66,
                        Data_67,
                        Data_68,
                        Data_69,
                        Data_70,
                        Data_71,
                        Data_72,
                        Data_73,
                        Data_74,
                        Data_75,
                        Data_76,
                        Data_77,
                        Data_78,
                        Data_79,
                        Data_80,
                        Data_81,
                        Data_82,
                        Data_83,
                        Data_84,
                        Data_85,
                        Data_86,
                        Data_87,
                        Data_88,
                        Data_89,
                        Data_90,
                        Data_91,
                        Data_92,
                        Data_93,
                        Data_94,
                        Data_95,
                        Data_96,
                        Data_97,
                        Data_98,
                        Data_99,
                        Data_100,
                        Data_101,
                        Data_102,
                        Data_103,
                        Data_104,
                        Data_105,
                        Data_106,
                        Data_107,
                        Data_108,
                        Data_109,
                        Data_110,
                        Data_111,
                        Data_112,
                        Data_113,
                        Data_114,
                        Data_115,
                        Data_116,
                        Data_117,
                        Data_118,
                        Data_119,
                        Data_120,
                        Data_121,
                        Data_122,
                        Data_123,
                        Data_124,
                        Data_125,
                        Data_126,
                        Data_127,
                        Data_128,
                        Data_129,
                        Data_130,
                        Data_131,
                        Data_132,
                        Data_133,
                        Data_134,
                        Data_135,
                        Data_136,
                        Data_137,
                        Data_138,
                        Data_139,
                        Data_140,
                        Data_141,
                        Data_142,
                        Data_143,
                        Data_144,
                        Data_145,
                        Data_146,
                        Data_147,
                        Data_148,
                        Data_149,
                        Data_150,
                        Data_151,
                        Data_152,
                        Data_153,
                        Data_154,
                        Data_155,
                        Data_156,
                        Data_157,
                        Data_158,
                        Data_159,
                        Data_160,
                        Data_161,
                        Data_162,
                        Data_163,
                        Data_164,
                        Data_165,
                        Data_166,
                        Data_167,
                        Data_168,
                        Data_169,
                        Data_170,
                        Data_171,
                        Data_172,
                        Data_173,
                        Data_174,
                        Data_175,
                        Data_176,
                        Data_177,
                        Data_178,
                        Data_179,
                        Data_180,
                        Data_181,
                        Data_182,
                        Data_183,
                        Data_184,
                        Data_185,
                        Data_186,
                        Data_187,
                        Data_188,
                        Data_189,
                        Data_190,
                        Data_191,
                        Data_192,
                        Data_193,
                        Data_194,
                        Data_195,
                        Data_196,
                        Data_197,
                        Data_198,
                        Data_199,
                        Data_200,
                        Data_201,
                        Data_202,
                        Data_203,
                        Data_204,
                        Data_205,
                        Data_206,
                        Data_207,
                        Data_208,
                        Data_209,
                        Data_210,
                        Data_211,
                        Data_212,
                        Data_213,
                        Data_214,
                        Data_215,
                        Data_216,
                        Data_217,
                        Data_218,
                        Data_219,
                        Data_220,
                        Data_221,
                        Data_222,
                        Data_223,
                        Data_224,
                        Data_225,
                        Data_226,
                        Data_227,
                        Data_228,
                        Data_229,
                        Data_230,
                        Data_231,
                        Data_232,
                        Data_233,
                        Data_234,
                        Data_235,
                        Data_236,
                        Data_237,
                        Data_238,
                        Data_239,
                        Data_240,
                        Data_241,
                        Data_242,
                        Data_243,
                        Data_244,
                        Data_245,
                        Data_246,
                        Data_247,
                        Data_248,
                        Data_249,
                        Data_250,
                        Data_251,
                        Data_252,
                        Data_253,
                        Data_254,
                        Data_255,
                        Data_256,
                        Data_257,
                        Data_258,
                        Data_259,
                        Data_260,
                        Data_261,
                        Data_262,
                        Data_263,
                        Data_264,
                        Data_265,
                        Data_266,
                        Data_267,
                        Data_268,
                        Data_269,
                        Data_270,
                        Data_271,
                        Data_272,
                        Data_273,
                        Data_274,
                        Data_275,
                        Data_276,
                        Data_277,
                        Data_278,
                        Data_279,
                        Data_280,
                        Data_281,
                        Data_282,
                        Data_283,
                        Data_284,
                        Data_285,
                        Data_286,
                        Data_287,
                        Data_288,
                        Data_289,
                        Data_290,
                        Data_291,
                        Data_292,
                        Data_293,
                        Data_294,
                        Data_295,
                        Data_296,
                        Data_297,
                        Data_298,
                        Data_299,
                        Data_300,
                        Data_301,
                        Data_302,
                        Data_303,
                        Data_304,
                        Data_305,
                        Data_306,
                        Data_307,
                        Data_308,
                        Data_309,
                        Data_310,
                        Data_311,
                        Data_312,
                        Data_313,
                        Data_314,
                        Data_315,
                        Data_316,
                        Data_317,
                        Data_318,
                        Data_319,
                        Data_320,
                        Data_321,
                        Data_322,
                        Data_323,
                        Data_324,
                        Data_325,
                        Data_326,
                        Data_327,
                        Data_328,
                        Data_329,
                        Data_330,
                        Data_331,
                        Data_332,
                        Data_333,
                        Data_334,
                        Data_335,
                        Data_336,
                        Data_337,
                        Data_338,
                        Data_339,
                        Data_340,
                        Data_341,
                        Data_342,
                        Data_343,
                        Data_344,
                        Data_345,
                        Data_346,
                        Data_347,
                        Data_348,
                        Data_349,
                        Data_350,
                        Data_351,
                        Data_352,
                        Data_353,
                        Data_354,
                        Data_355,
                        Data_356,
                        Data_357,
                        Data_358,
                        Data_359,
                        Data_360,
                        Data_361,
                        Data_362,
                        Data_363,
                        Data_364,
                        Data_365,
                        Data_366,
                        Data_367,
                        Data_368,
                        Data_369,
                        Data_370,
                        Data_371,
                        Data_372,
                        Data_373,
                        Data_374,
                        Data_375,
                        Data_376,
                        Data_377,
                        Data_378,
                        Data_379,
                        Data_380,
                        Data_381,
                        Data_382,
                        Data_383,
                        Data_384,
                        Data_385,
                        Data_386,
                        Data_387,
                        Data_388,
                        Data_389,
                        Data_390,
                        Data_391,
                        Data_392,
                        Data_393,
                        Data_394,
                        Data_395,
                        Data_396,
                        Data_397,
                        Data_398,
                        Data_399,
                        Data_400,
                        Data_401,
                        Data_402,
                        Data_403,
                        Data_404,
                        Data_405,
                        Data_406,
                        Data_407,
                        Data_408,
                        Data_409,
                        Data_410,
                        Data_411,
                        Data_412,
                        Data_413,
                        Data_414,
                        Data_415,
                        Data_416,
                        Data_417,
                        Data_418,
                        Data_419,
                        Data_420,
                        Data_421,
                        Data_422,
                        Data_423,
                        Data_424,
                        Data_425,
                        Data_426,
                        Data_427,
                        Data_428,
                        Data_429,
                        Data_430,
                        Data_431,
                        Data_432,
                        Data_433,
                        Data_434,
                        Data_435,
                        Data_436,
                        Data_437,
                        Data_438,
                        Data_439,
                        Data_440,
                        Data_441,
                        Data_442,
                        Data_443,
                        Data_444,
                        Data_445,
                        Data_446,
                        Data_447,
                        Data_448,
                        Data_449,
                        Data_450,
                        Data_451,
                        Data_452,
                        Data_453,
                        Data_454,
                        Data_455,
                        Data_456,
                        Data_457,
                        Data_458,
                        Data_459,
                        Data_460,
                        Data_461,
                        Data_462,
                        Data_463,
                        Data_464,
                        Data_465,
                        Data_466,
                        Data_467,
                        Data_468,
                        Data_469,
                        Data_470,
                        Data_471,
                        Data_472,
                        Data_473,
                        Data_474,
                        Data_475,
                        Data_476,
                        Data_477,
                        Data_478,
                        Data_479,
                        Data_480,
                        Data_481,
                        Data_482,
                        Data_483,
                        Data_484,
                        Data_485,
                        Data_486,
                        Data_487,
                        Data_488,
                        Data_489,
                        Data_490,
                        Data_491,
                        Data_492,
                        Data_493,
                        Data_494,
                        Data_495,
                        Data_496,
                        Data_497,
                        Data_498,
                        Data_499,
                        Data_500,
                        Data_501,
                        Data_502,
                        Data_503,
                        Data_504,
                        Data_505,
                        Data_506,
                        Data_507,
                        Data_508,
                        Data_509,
                        Data_510,
                        Data_511,
                        Data_512,
                        Data_513,
                        Data_514,
                        Data_515,
                        Data_516,
                        Data_517,
                        Data_518,
                        Data_519,
                        Data_520,
                        Data_521,
                        Data_522,
                        Data_523,
                        Data_524,
                        Data_525,
                        Data_526,
                        Data_527,
                        Data_528,
                        Data_529,
                        Data_530,
                        Data_531,
                        Data_532,
                        Data_533,
                        Data_534,
                        Data_535,
                        Data_536,
                        Data_537,
                        Data_538,
                        Data_539,
                        Data_540,
                        Data_541,
                        Data_542,
                        Data_543,
                        Data_544,
                        Data_545,
                        Data_546,
                        Data_547,
                        Data_548,
                        Data_549,
                        Data_550,
                        Data_551,
                        Data_552,
                        Data_553,
                        Data_554,
                        Data_555,
                        Data_556,
                        Data_557,
                        Data_558,
                        Data_559,
                        Data_560,
                        Data_561,
                        Data_562,
                        Data_563,
                        Data_564,
                        Data_565,
                        Data_566,
                        Data_567,
                        Data_568,
                        Data_569,
                        Data_570,
                        Data_571,
                        Data_572,
                        Data_573,
                        Data_574,
                        Data_575,
                        Data_576,
                        Data_577,
                        Data_578,
                        Data_579,
                        Data_580,
                        Data_581,
                        Data_582,
                        Data_583,
                        Data_584,
                        Data_585,
                        Data_586,
                        Data_587,
                        Data_588,
                        Data_589,
                        Data_590,
                        Data_591,
                        Data_592,
                        Data_593,
                        Data_594,
                        Data_595,
                        Data_596,
                        Data_597,
                        Data_598,
                        Data_599,
                        Data_600,
                        Data_601,
                        Data_602,
                        Data_603,
                        Data_604,
                        Data_605,
                        Data_606,
                        Data_607,
                        Data_608,
                        Data_609,
                        Data_610,
                        Data_611,
                        Data_612,
                        Data_613,
                        Data_614,
                        Data_615,
                        Data_616,
                        Data_617,
                        Data_618,
                        Data_619,
                        Data_620,
                        Data_621,
                        Data_622,
                        Data_623,
                        Data_624,
                        Data_625,
                        Data_626,
                        Data_627,
                        Data_628,
                        Data_629,
                        Data_630,
                        Data_631,
                        Data_632,
                        Data_633,
                        Data_634,
                        Data_635,
                        Data_636,
                        Data_637,
                        Data_638,
                        Data_639,
                        Data_640,
                        Data_641,
                        Data_642,
                        Data_643,
                        Data_644,
                        Data_645,
                        Data_646,
                        Data_647,
                        Data_648,
                        Data_649,
                        Data_650,
                        Data_651,
                        Data_652,
                        Data_653,
                        Data_654,
                        Data_655,
                        Data_656,
                        Data_657,
                        Data_658,
                        Data_659,
                        Data_660,
                        Data_661,
                        Data_662,
                        Data_663,
                        Data_664,
                        Data_665,
                        Data_666,
                        Data_667,
                        Data_668,
                        Data_669,
                        Data_670,
                        Data_671,
                        Data_672,
                        Data_673,
                        Data_674,
                        Data_675,
                        Data_676,
                        Data_677,
                        Data_678,
                        Data_679,
                        Data_680,
                        Data_681,
                        Data_682,
                        Data_683,
                        Data_684,
                        Data_685,
                        Data_686,
                        Data_687,
                        Data_688,
                        Data_689,
                        Data_690,
                        Data_691,
                        Data_692,
                        Data_693,
                        Data_694,
                        Data_695,
                        Data_696,
                        Data_697,
                        Data_698,
                        Data_699,
                        Data_700,
                        Data_701,
                        Data_702,
                        Data_703,
                        Data_704,
                        Data_705,
                        Data_706,
                        Data_707,
                        Data_708,
                        Data_709,
                        Data_710,
                        Data_711,
                        Data_712,
                        Data_713,
                        Data_714,
                        Data_715,
                        Data_716,
                        Data_717,
                        Data_718,
                        Data_719,
                        Data_720,
                        Data_721,
                        Data_722,
                        Data_723,
                        Data_724,
                        Data_725,
                        Data_726,
                        Data_727,
                        Data_728,
                        Data_729,
                        Data_730,
                        Data_731,
                        Data_732,
                        Data_733,
                        Data_734,
                        Data_735,
                        Data_736,
                        Data_737,
                        Data_738,
                        Data_739,
                        Data_740,
                        Data_741,
                        Data_742,
                        Data_743,
                        Data_744,
                        Data_745,
                        Data_746,
                        Data_747,
                        Data_748,
                        Data_749,
                        Data_750,
                        Data_751,
                        Data_752,
                        Data_753,
                        Data_754,
                        Data_755,
                        Data_756,
                        Data_757,
                        Data_758,
                        Data_759,
                        Data_760,
                        Data_761,
                        Data_762,
                        Data_763,
                        Data_764,
                        Data_765,
                        Data_766,
                        Data_767,
                        Data_768,
                        Data_769,
                        Data_770,
                        Data_771,
                        Data_772,
                        Data_773,
                        Data_774,
                        Data_775,
                        Data_776,
                        Data_777,
                        Data_778,
                        Data_779,
                        Data_780,
                        Data_781,
                        Data_782,
                        Data_783,
                        Data_784,
                        Data_785,
                        Data_786,
                        Data_787,
                        Data_788,
                        Data_789,
                        Data_790,
                        Data_791,
                        Data_792,
                        Data_793,
                        Data_794,
                        Data_795,
                        Data_796,
                        Data_797,
                        Data_798,
                        Data_799,
                        Data_800,
                        Data_801,
                        Data_802,
                        Data_803,
                        Data_804,
                        Data_805,
                        Data_806,
                        Data_807,
                        Data_808,
                        Data_809,
                        Data_810,
                        Data_811,
                        Data_812,
                        Data_813,
                        Data_814,
                        Data_815,
                        Data_816,
                        Data_817,
                        Data_818,
                        Data_819,
                        Data_820,
                        Data_821,
                        Data_822,
                        Data_823,
                        Data_824,
                        Data_825,
                        Data_826,
                        Data_827,
                        Data_828,
                        Data_829,
                        Data_830,
                        Data_831,
                        Data_832,
                        Data_833,
                        Data_834,
                        Data_835,
                        Data_836,
                        Data_837,
                        Data_838,
                        Data_839,
                        Data_840,
                        Data_841,
                        Data_842,
                        Data_843,
                        Data_844,
                        Data_845,
                        Data_846,
                        Data_847,
                        Data_848,
                        Data_849,
                        Data_850,
                        Data_851,
                        Data_852,
                        Data_853,
                        Data_854,
                        Data_855,
                        Data_856,
                        Data_857,
                        Data_858,
                        Data_859,
                        Data_860,
                        Data_861,
                        Data_862,
                        Data_863,
                        Data_864,
                        Data_865,
                        Data_866,
                        Data_867,
                        Data_868,
                        Data_869,
                        Data_870,
                        Data_871,
                        Data_872,
                        Data_873,
                        Data_874,
                        Data_875,
                        Data_876,
                        Data_877,
                        Data_878,
                        Data_879,
                        Data_880,
                        Data_881,
                        Data_882,
                        Data_883,
                        Data_884,
                        Data_885,
                        Data_886,
                        Data_887,
                        Data_888,
                        Data_889,
                        Data_890,
                        Data_891,
                        Data_892,
                        Data_893,
                        Data_894,
                        Data_895,
                        Data_896,
                        Data_897,
                        Data_898,
                        Data_899,
                        Data_900,
                        Data_901,
                        Data_902,
                        Data_903,
                        Data_904,
                        Data_905,
                        Data_906,
                        Data_907,
                        Data_908,
                        Data_909,
                        Data_910,
                        Data_911,
                        Data_912,
                        Data_913,
                        Data_914,
                        Data_915,
                        Data_916,
                        Data_917,
                        Data_918,
                        Data_919,
                        Data_920,
                        Data_921,
                        Data_922,
                        Data_923,
                        Data_924,
                        Data_925,
                        Data_926,
                        Data_927,
                        Data_928,
                        Data_929,
                        Data_930,
                        Data_931,
                        Data_932,
                        Data_933,
                        Data_934,
                        Data_935,
                        Data_936,
                        Data_937,
                        Data_938,
                        Data_939,
                        Data_940,
                        Data_941,
                        Data_942,
                        Data_943,
                        Data_944,
                        Data_945,
                        Data_946,
                        Data_947,
                        Data_948,
                        Data_949,
                        Data_950,
                        Data_951,
                        Data_952,
                        Data_953,
                        Data_954,
                        Data_955,
                        Data_956,
                        Data_957,
                        Data_958,
                        Data_959,
                        Data_960,
                        Data_961,
                        Data_962,
                        Data_963,
                        Data_964,
                        Data_965,
                        Data_966,
                        Data_967,
                        Data_968,
                        Data_969,
                        Data_970,
                        Data_971,
                        Data_972,
                        Data_973,
                        Data_974,
                        Data_975,
                        Data_976,
                        Data_977,
                        Data_978,
                        Data_979,
                        Data_980,
                        Data_981,
                        Data_982,
                        Data_983,
                        Data_984,
                        Data_985,
                        Data_986,
                        Data_987,
                        Data_988,
                        Data_989,
                        Data_990,
                        Data_991,
                        Data_992,
                        Data_993,
                        Data_994,
                        Data_995,
                        Data_996,
                        Data_997,
                        Data_998,
                        Data_999,
                        Data_1000)
  
}
##### veri setlerini bir liste halinde birlestirdik ##

##### liste yaptigimiz icin datasetlerini sil####
{
  remove(Data_1)
  remove(Data_2)
  remove(Data_3)
  remove(Data_4)
  remove(Data_5)
  remove(Data_6)
  remove(Data_7)
  remove(Data_8)
  remove(Data_9)
  remove(Data_10)
  remove(Data_11)
  remove(Data_12)
  remove(Data_13)
  remove(Data_14)
  remove(Data_15)
  remove(Data_16)
  remove(Data_17)
  remove(Data_18)
  remove(Data_19)
  remove(Data_20)
  remove(Data_21)
  remove(Data_22)
  remove(Data_23)
  remove(Data_24)
  remove(Data_25)
  remove(Data_26)
  remove(Data_27)
  remove(Data_28)
  remove(Data_29)
  remove(Data_30)
  remove(Data_31)
  remove(Data_32)
  remove(Data_33)
  remove(Data_34)
  remove(Data_35)
  remove(Data_36)
  remove(Data_37)
  remove(Data_38)
  remove(Data_39)
  remove(Data_40)
  remove(Data_41)
  remove(Data_42)
  remove(Data_43)
  remove(Data_44)
  remove(Data_45)
  remove(Data_46)
  remove(Data_47)
  remove(Data_48)
  remove(Data_49)
  remove(Data_50)
  remove(Data_51)
  remove(Data_52)
  remove(Data_53)
  remove(Data_54)
  remove(Data_55)
  remove(Data_56)
  remove(Data_57)
  remove(Data_58)
  remove(Data_59)
  remove(Data_60)
  remove(Data_61)
  remove(Data_62)
  remove(Data_63)
  remove(Data_64)
  remove(Data_65)
  remove(Data_66)
  remove(Data_67)
  remove(Data_68)
  remove(Data_69)
  remove(Data_70)
  remove(Data_71)
  remove(Data_72)
  remove(Data_73)
  remove(Data_74)
  remove(Data_75)
  remove(Data_76)
  remove(Data_77)
  remove(Data_78)
  remove(Data_79)
  remove(Data_80)
  remove(Data_81)
  remove(Data_82)
  remove(Data_83)
  remove(Data_84)
  remove(Data_85)
  remove(Data_86)
  remove(Data_87)
  remove(Data_88)
  remove(Data_89)
  remove(Data_90)
  remove(Data_91)
  remove(Data_92)
  remove(Data_93)
  remove(Data_94)
  remove(Data_95)
  remove(Data_96)
  remove(Data_97)
  remove(Data_98)
  remove(Data_99)
  remove(Data_100)
  remove(Data_101)
  remove(Data_102)
  remove(Data_103)
  remove(Data_104)
  remove(Data_105)
  remove(Data_106)
  remove(Data_107)
  remove(Data_108)
  remove(Data_109)
  remove(Data_110)
  remove(Data_111)
  remove(Data_112)
  remove(Data_113)
  remove(Data_114)
  remove(Data_115)
  remove(Data_116)
  remove(Data_117)
  remove(Data_118)
  remove(Data_119)
  remove(Data_120)
  remove(Data_121)
  remove(Data_122)
  remove(Data_123)
  remove(Data_124)
  remove(Data_125)
  remove(Data_126)
  remove(Data_127)
  remove(Data_128)
  remove(Data_129)
  remove(Data_130)
  remove(Data_131)
  remove(Data_132)
  remove(Data_133)
  remove(Data_134)
  remove(Data_135)
  remove(Data_136)
  remove(Data_137)
  remove(Data_138)
  remove(Data_139)
  remove(Data_140)
  remove(Data_141)
  remove(Data_142)
  remove(Data_143)
  remove(Data_144)
  remove(Data_145)
  remove(Data_146)
  remove(Data_147)
  remove(Data_148)
  remove(Data_149)
  remove(Data_150)
  remove(Data_151)
  remove(Data_152)
  remove(Data_153)
  remove(Data_154)
  remove(Data_155)
  remove(Data_156)
  remove(Data_157)
  remove(Data_158)
  remove(Data_159)
  remove(Data_160)
  remove(Data_161)
  remove(Data_162)
  remove(Data_163)
  remove(Data_164)
  remove(Data_165)
  remove(Data_166)
  remove(Data_167)
  remove(Data_168)
  remove(Data_169)
  remove(Data_170)
  remove(Data_171)
  remove(Data_172)
  remove(Data_173)
  remove(Data_174)
  remove(Data_175)
  remove(Data_176)
  remove(Data_177)
  remove(Data_178)
  remove(Data_179)
  remove(Data_180)
  remove(Data_181)
  remove(Data_182)
  remove(Data_183)
  remove(Data_184)
  remove(Data_185)
  remove(Data_186)
  remove(Data_187)
  remove(Data_188)
  remove(Data_189)
  remove(Data_190)
  remove(Data_191)
  remove(Data_192)
  remove(Data_193)
  remove(Data_194)
  remove(Data_195)
  remove(Data_196)
  remove(Data_197)
  remove(Data_198)
  remove(Data_199)
  remove(Data_200)
  remove(Data_201)
  remove(Data_202)
  remove(Data_203)
  remove(Data_204)
  remove(Data_205)
  remove(Data_206)
  remove(Data_207)
  remove(Data_208)
  remove(Data_209)
  remove(Data_210)
  remove(Data_211)
  remove(Data_212)
  remove(Data_213)
  remove(Data_214)
  remove(Data_215)
  remove(Data_216)
  remove(Data_217)
  remove(Data_218)
  remove(Data_219)
  remove(Data_220)
  remove(Data_221)
  remove(Data_222)
  remove(Data_223)
  remove(Data_224)
  remove(Data_225)
  remove(Data_226)
  remove(Data_227)
  remove(Data_228)
  remove(Data_229)
  remove(Data_230)
  remove(Data_231)
  remove(Data_232)
  remove(Data_233)
  remove(Data_234)
  remove(Data_235)
  remove(Data_236)
  remove(Data_237)
  remove(Data_238)
  remove(Data_239)
  remove(Data_240)
  remove(Data_241)
  remove(Data_242)
  remove(Data_243)
  remove(Data_244)
  remove(Data_245)
  remove(Data_246)
  remove(Data_247)
  remove(Data_248)
  remove(Data_249)
  remove(Data_250)
  remove(Data_251)
  remove(Data_252)
  remove(Data_253)
  remove(Data_254)
  remove(Data_255)
  remove(Data_256)
  remove(Data_257)
  remove(Data_258)
  remove(Data_259)
  remove(Data_260)
  remove(Data_261)
  remove(Data_262)
  remove(Data_263)
  remove(Data_264)
  remove(Data_265)
  remove(Data_266)
  remove(Data_267)
  remove(Data_268)
  remove(Data_269)
  remove(Data_270)
  remove(Data_271)
  remove(Data_272)
  remove(Data_273)
  remove(Data_274)
  remove(Data_275)
  remove(Data_276)
  remove(Data_277)
  remove(Data_278)
  remove(Data_279)
  remove(Data_280)
  remove(Data_281)
  remove(Data_282)
  remove(Data_283)
  remove(Data_284)
  remove(Data_285)
  remove(Data_286)
  remove(Data_287)
  remove(Data_288)
  remove(Data_289)
  remove(Data_290)
  remove(Data_291)
  remove(Data_292)
  remove(Data_293)
  remove(Data_294)
  remove(Data_295)
  remove(Data_296)
  remove(Data_297)
  remove(Data_298)
  remove(Data_299)
  remove(Data_300)
  remove(Data_301)
  remove(Data_302)
  remove(Data_303)
  remove(Data_304)
  remove(Data_305)
  remove(Data_306)
  remove(Data_307)
  remove(Data_308)
  remove(Data_309)
  remove(Data_310)
  remove(Data_311)
  remove(Data_312)
  remove(Data_313)
  remove(Data_314)
  remove(Data_315)
  remove(Data_316)
  remove(Data_317)
  remove(Data_318)
  remove(Data_319)
  remove(Data_320)
  remove(Data_321)
  remove(Data_322)
  remove(Data_323)
  remove(Data_324)
  remove(Data_325)
  remove(Data_326)
  remove(Data_327)
  remove(Data_328)
  remove(Data_329)
  remove(Data_330)
  remove(Data_331)
  remove(Data_332)
  remove(Data_333)
  remove(Data_334)
  remove(Data_335)
  remove(Data_336)
  remove(Data_337)
  remove(Data_338)
  remove(Data_339)
  remove(Data_340)
  remove(Data_341)
  remove(Data_342)
  remove(Data_343)
  remove(Data_344)
  remove(Data_345)
  remove(Data_346)
  remove(Data_347)
  remove(Data_348)
  remove(Data_349)
  remove(Data_350)
  remove(Data_351)
  remove(Data_352)
  remove(Data_353)
  remove(Data_354)
  remove(Data_355)
  remove(Data_356)
  remove(Data_357)
  remove(Data_358)
  remove(Data_359)
  remove(Data_360)
  remove(Data_361)
  remove(Data_362)
  remove(Data_363)
  remove(Data_364)
  remove(Data_365)
  remove(Data_366)
  remove(Data_367)
  remove(Data_368)
  remove(Data_369)
  remove(Data_370)
  remove(Data_371)
  remove(Data_372)
  remove(Data_373)
  remove(Data_374)
  remove(Data_375)
  remove(Data_376)
  remove(Data_377)
  remove(Data_378)
  remove(Data_379)
  remove(Data_380)
  remove(Data_381)
  remove(Data_382)
  remove(Data_383)
  remove(Data_384)
  remove(Data_385)
  remove(Data_386)
  remove(Data_387)
  remove(Data_388)
  remove(Data_389)
  remove(Data_390)
  remove(Data_391)
  remove(Data_392)
  remove(Data_393)
  remove(Data_394)
  remove(Data_395)
  remove(Data_396)
  remove(Data_397)
  remove(Data_398)
  remove(Data_399)
  remove(Data_400)
  remove(Data_401)
  remove(Data_402)
  remove(Data_403)
  remove(Data_404)
  remove(Data_405)
  remove(Data_406)
  remove(Data_407)
  remove(Data_408)
  remove(Data_409)
  remove(Data_410)
  remove(Data_411)
  remove(Data_412)
  remove(Data_413)
  remove(Data_414)
  remove(Data_415)
  remove(Data_416)
  remove(Data_417)
  remove(Data_418)
  remove(Data_419)
  remove(Data_420)
  remove(Data_421)
  remove(Data_422)
  remove(Data_423)
  remove(Data_424)
  remove(Data_425)
  remove(Data_426)
  remove(Data_427)
  remove(Data_428)
  remove(Data_429)
  remove(Data_430)
  remove(Data_431)
  remove(Data_432)
  remove(Data_433)
  remove(Data_434)
  remove(Data_435)
  remove(Data_436)
  remove(Data_437)
  remove(Data_438)
  remove(Data_439)
  remove(Data_440)
  remove(Data_441)
  remove(Data_442)
  remove(Data_443)
  remove(Data_444)
  remove(Data_445)
  remove(Data_446)
  remove(Data_447)
  remove(Data_448)
  remove(Data_449)
  remove(Data_450)
  remove(Data_451)
  remove(Data_452)
  remove(Data_453)
  remove(Data_454)
  remove(Data_455)
  remove(Data_456)
  remove(Data_457)
  remove(Data_458)
  remove(Data_459)
  remove(Data_460)
  remove(Data_461)
  remove(Data_462)
  remove(Data_463)
  remove(Data_464)
  remove(Data_465)
  remove(Data_466)
  remove(Data_467)
  remove(Data_468)
  remove(Data_469)
  remove(Data_470)
  remove(Data_471)
  remove(Data_472)
  remove(Data_473)
  remove(Data_474)
  remove(Data_475)
  remove(Data_476)
  remove(Data_477)
  remove(Data_478)
  remove(Data_479)
  remove(Data_480)
  remove(Data_481)
  remove(Data_482)
  remove(Data_483)
  remove(Data_484)
  remove(Data_485)
  remove(Data_486)
  remove(Data_487)
  remove(Data_488)
  remove(Data_489)
  remove(Data_490)
  remove(Data_491)
  remove(Data_492)
  remove(Data_493)
  remove(Data_494)
  remove(Data_495)
  remove(Data_496)
  remove(Data_497)
  remove(Data_498)
  remove(Data_499)
  remove(Data_500)
  remove(Data_501)
  remove(Data_502)
  remove(Data_503)
  remove(Data_504)
  remove(Data_505)
  remove(Data_506)
  remove(Data_507)
  remove(Data_508)
  remove(Data_509)
  remove(Data_510)
  remove(Data_511)
  remove(Data_512)
  remove(Data_513)
  remove(Data_514)
  remove(Data_515)
  remove(Data_516)
  remove(Data_517)
  remove(Data_518)
  remove(Data_519)
  remove(Data_520)
  remove(Data_521)
  remove(Data_522)
  remove(Data_523)
  remove(Data_524)
  remove(Data_525)
  remove(Data_526)
  remove(Data_527)
  remove(Data_528)
  remove(Data_529)
  remove(Data_530)
  remove(Data_531)
  remove(Data_532)
  remove(Data_533)
  remove(Data_534)
  remove(Data_535)
  remove(Data_536)
  remove(Data_537)
  remove(Data_538)
  remove(Data_539)
  remove(Data_540)
  remove(Data_541)
  remove(Data_542)
  remove(Data_543)
  remove(Data_544)
  remove(Data_545)
  remove(Data_546)
  remove(Data_547)
  remove(Data_548)
  remove(Data_549)
  remove(Data_550)
  remove(Data_551)
  remove(Data_552)
  remove(Data_553)
  remove(Data_554)
  remove(Data_555)
  remove(Data_556)
  remove(Data_557)
  remove(Data_558)
  remove(Data_559)
  remove(Data_560)
  remove(Data_561)
  remove(Data_562)
  remove(Data_563)
  remove(Data_564)
  remove(Data_565)
  remove(Data_566)
  remove(Data_567)
  remove(Data_568)
  remove(Data_569)
  remove(Data_570)
  remove(Data_571)
  remove(Data_572)
  remove(Data_573)
  remove(Data_574)
  remove(Data_575)
  remove(Data_576)
  remove(Data_577)
  remove(Data_578)
  remove(Data_579)
  remove(Data_580)
  remove(Data_581)
  remove(Data_582)
  remove(Data_583)
  remove(Data_584)
  remove(Data_585)
  remove(Data_586)
  remove(Data_587)
  remove(Data_588)
  remove(Data_589)
  remove(Data_590)
  remove(Data_591)
  remove(Data_592)
  remove(Data_593)
  remove(Data_594)
  remove(Data_595)
  remove(Data_596)
  remove(Data_597)
  remove(Data_598)
  remove(Data_599)
  remove(Data_600)
  remove(Data_601)
  remove(Data_602)
  remove(Data_603)
  remove(Data_604)
  remove(Data_605)
  remove(Data_606)
  remove(Data_607)
  remove(Data_608)
  remove(Data_609)
  remove(Data_610)
  remove(Data_611)
  remove(Data_612)
  remove(Data_613)
  remove(Data_614)
  remove(Data_615)
  remove(Data_616)
  remove(Data_617)
  remove(Data_618)
  remove(Data_619)
  remove(Data_620)
  remove(Data_621)
  remove(Data_622)
  remove(Data_623)
  remove(Data_624)
  remove(Data_625)
  remove(Data_626)
  remove(Data_627)
  remove(Data_628)
  remove(Data_629)
  remove(Data_630)
  remove(Data_631)
  remove(Data_632)
  remove(Data_633)
  remove(Data_634)
  remove(Data_635)
  remove(Data_636)
  remove(Data_637)
  remove(Data_638)
  remove(Data_639)
  remove(Data_640)
  remove(Data_641)
  remove(Data_642)
  remove(Data_643)
  remove(Data_644)
  remove(Data_645)
  remove(Data_646)
  remove(Data_647)
  remove(Data_648)
  remove(Data_649)
  remove(Data_650)
  remove(Data_651)
  remove(Data_652)
  remove(Data_653)
  remove(Data_654)
  remove(Data_655)
  remove(Data_656)
  remove(Data_657)
  remove(Data_658)
  remove(Data_659)
  remove(Data_660)
  remove(Data_661)
  remove(Data_662)
  remove(Data_663)
  remove(Data_664)
  remove(Data_665)
  remove(Data_666)
  remove(Data_667)
  remove(Data_668)
  remove(Data_669)
  remove(Data_670)
  remove(Data_671)
  remove(Data_672)
  remove(Data_673)
  remove(Data_674)
  remove(Data_675)
  remove(Data_676)
  remove(Data_677)
  remove(Data_678)
  remove(Data_679)
  remove(Data_680)
  remove(Data_681)
  remove(Data_682)
  remove(Data_683)
  remove(Data_684)
  remove(Data_685)
  remove(Data_686)
  remove(Data_687)
  remove(Data_688)
  remove(Data_689)
  remove(Data_690)
  remove(Data_691)
  remove(Data_692)
  remove(Data_693)
  remove(Data_694)
  remove(Data_695)
  remove(Data_696)
  remove(Data_697)
  remove(Data_698)
  remove(Data_699)
  remove(Data_700)
  remove(Data_701)
  remove(Data_702)
  remove(Data_703)
  remove(Data_704)
  remove(Data_705)
  remove(Data_706)
  remove(Data_707)
  remove(Data_708)
  remove(Data_709)
  remove(Data_710)
  remove(Data_711)
  remove(Data_712)
  remove(Data_713)
  remove(Data_714)
  remove(Data_715)
  remove(Data_716)
  remove(Data_717)
  remove(Data_718)
  remove(Data_719)
  remove(Data_720)
  remove(Data_721)
  remove(Data_722)
  remove(Data_723)
  remove(Data_724)
  remove(Data_725)
  remove(Data_726)
  remove(Data_727)
  remove(Data_728)
  remove(Data_729)
  remove(Data_730)
  remove(Data_731)
  remove(Data_732)
  remove(Data_733)
  remove(Data_734)
  remove(Data_735)
  remove(Data_736)
  remove(Data_737)
  remove(Data_738)
  remove(Data_739)
  remove(Data_740)
  remove(Data_741)
  remove(Data_742)
  remove(Data_743)
  remove(Data_744)
  remove(Data_745)
  remove(Data_746)
  remove(Data_747)
  remove(Data_748)
  remove(Data_749)
  remove(Data_750)
  remove(Data_751)
  remove(Data_752)
  remove(Data_753)
  remove(Data_754)
  remove(Data_755)
  remove(Data_756)
  remove(Data_757)
  remove(Data_758)
  remove(Data_759)
  remove(Data_760)
  remove(Data_761)
  remove(Data_762)
  remove(Data_763)
  remove(Data_764)
  remove(Data_765)
  remove(Data_766)
  remove(Data_767)
  remove(Data_768)
  remove(Data_769)
  remove(Data_770)
  remove(Data_771)
  remove(Data_772)
  remove(Data_773)
  remove(Data_774)
  remove(Data_775)
  remove(Data_776)
  remove(Data_777)
  remove(Data_778)
  remove(Data_779)
  remove(Data_780)
  remove(Data_781)
  remove(Data_782)
  remove(Data_783)
  remove(Data_784)
  remove(Data_785)
  remove(Data_786)
  remove(Data_787)
  remove(Data_788)
  remove(Data_789)
  remove(Data_790)
  remove(Data_791)
  remove(Data_792)
  remove(Data_793)
  remove(Data_794)
  remove(Data_795)
  remove(Data_796)
  remove(Data_797)
  remove(Data_798)
  remove(Data_799)
  remove(Data_800)
  remove(Data_801)
  remove(Data_802)
  remove(Data_803)
  remove(Data_804)
  remove(Data_805)
  remove(Data_806)
  remove(Data_807)
  remove(Data_808)
  remove(Data_809)
  remove(Data_810)
  remove(Data_811)
  remove(Data_812)
  remove(Data_813)
  remove(Data_814)
  remove(Data_815)
  remove(Data_816)
  remove(Data_817)
  remove(Data_818)
  remove(Data_819)
  remove(Data_820)
  remove(Data_821)
  remove(Data_822)
  remove(Data_823)
  remove(Data_824)
  remove(Data_825)
  remove(Data_826)
  remove(Data_827)
  remove(Data_828)
  remove(Data_829)
  remove(Data_830)
  remove(Data_831)
  remove(Data_832)
  remove(Data_833)
  remove(Data_834)
  remove(Data_835)
  remove(Data_836)
  remove(Data_837)
  remove(Data_838)
  remove(Data_839)
  remove(Data_840)
  remove(Data_841)
  remove(Data_842)
  remove(Data_843)
  remove(Data_844)
  remove(Data_845)
  remove(Data_846)
  remove(Data_847)
  remove(Data_848)
  remove(Data_849)
  remove(Data_850)
  remove(Data_851)
  remove(Data_852)
  remove(Data_853)
  remove(Data_854)
  remove(Data_855)
  remove(Data_856)
  remove(Data_857)
  remove(Data_858)
  remove(Data_859)
  remove(Data_860)
  remove(Data_861)
  remove(Data_862)
  remove(Data_863)
  remove(Data_864)
  remove(Data_865)
  remove(Data_866)
  remove(Data_867)
  remove(Data_868)
  remove(Data_869)
  remove(Data_870)
  remove(Data_871)
  remove(Data_872)
  remove(Data_873)
  remove(Data_874)
  remove(Data_875)
  remove(Data_876)
  remove(Data_877)
  remove(Data_878)
  remove(Data_879)
  remove(Data_880)
  remove(Data_881)
  remove(Data_882)
  remove(Data_883)
  remove(Data_884)
  remove(Data_885)
  remove(Data_886)
  remove(Data_887)
  remove(Data_888)
  remove(Data_889)
  remove(Data_890)
  remove(Data_891)
  remove(Data_892)
  remove(Data_893)
  remove(Data_894)
  remove(Data_895)
  remove(Data_896)
  remove(Data_897)
  remove(Data_898)
  remove(Data_899)
  remove(Data_900)
  remove(Data_901)
  remove(Data_902)
  remove(Data_903)
  remove(Data_904)
  remove(Data_905)
  remove(Data_906)
  remove(Data_907)
  remove(Data_908)
  remove(Data_909)
  remove(Data_910)
  remove(Data_911)
  remove(Data_912)
  remove(Data_913)
  remove(Data_914)
  remove(Data_915)
  remove(Data_916)
  remove(Data_917)
  remove(Data_918)
  remove(Data_919)
  remove(Data_920)
  remove(Data_921)
  remove(Data_922)
  remove(Data_923)
  remove(Data_924)
  remove(Data_925)
  remove(Data_926)
  remove(Data_927)
  remove(Data_928)
  remove(Data_929)
  remove(Data_930)
  remove(Data_931)
  remove(Data_932)
  remove(Data_933)
  remove(Data_934)
  remove(Data_935)
  remove(Data_936)
  remove(Data_937)
  remove(Data_938)
  remove(Data_939)
  remove(Data_940)
  remove(Data_941)
  remove(Data_942)
  remove(Data_943)
  remove(Data_944)
  remove(Data_945)
  remove(Data_946)
  remove(Data_947)
  remove(Data_948)
  remove(Data_949)
  remove(Data_950)
  remove(Data_951)
  remove(Data_952)
  remove(Data_953)
  remove(Data_954)
  remove(Data_955)
  remove(Data_956)
  remove(Data_957)
  remove(Data_958)
  remove(Data_959)
  remove(Data_960)
  remove(Data_961)
  remove(Data_962)
  remove(Data_963)
  remove(Data_964)
  remove(Data_965)
  remove(Data_966)
  remove(Data_967)
  remove(Data_968)
  remove(Data_969)
  remove(Data_970)
  remove(Data_971)
  remove(Data_972)
  remove(Data_973)
  remove(Data_974)
  remove(Data_975)
  remove(Data_976)
  remove(Data_977)
  remove(Data_978)
  remove(Data_979)
  remove(Data_980)
  remove(Data_981)
  remove(Data_982)
  remove(Data_983)
  remove(Data_984)
  remove(Data_985)
  remove(Data_986)
  remove(Data_987)
  remove(Data_988)
  remove(Data_989)
  remove(Data_990)
  remove(Data_991)
  remove(Data_992)
  remove(Data_993)
  remove(Data_994)
  remove(Data_995)
  remove(Data_996)
  remove(Data_997)
  remove(Data_998)
  remove(Data_999)
  remove(Data_1000)
  
  
  
}
##### liste yaptigimiz icin datasetlerini sildik#
remove(variable_A); remove(variable_B); remove(variable_C)
remove(variable_D); remove(variable_E)


##### Katsayilara ve indekslere bakalim ####
{
  inf.cri.values <- data.frame(srmr=double(),gfi=double(),
                               agfi=double(),cfi=double(),nfi=double(),
                               nnfi=double(),ifi=double(),rmsea=double(),
                               chisq=double(),df=double(),relchisq=double())
  coeffs <- data.frame()
  i<-1
  while(i<1001){
    fit <- sem(model, data = ind_data_list[[i]])
    coef <- summary(fit,standardized=TRUE)
    coef <- max(coef[["pe"]][["pvalue"]],na.rm = TRUE)
    coeffs <- rbind(coeffs,coef)
    #coefs<- summary(fit, standardized = TRUE)
    f_meas<- fitMeasures(fit, fit.measures = c("srmr", "gfi","agfi",
                                               "cfi","nfi","nnfi","ifi", "rmsea",
                                               "chisq","df"))
    new_values <- list(srmr=round(f_meas[1],3),
                       gfi=round(f_meas[2],3),
                       agfi=round(f_meas[3],3),
                       cfi=round(f_meas[4],3),
                       nfi=round(f_meas[5],3),
                       nnfi=round(f_meas[6],3),
                       ifi=round(f_meas[7],3),
                       rmsea=round(f_meas[8],3),
                       chisq=round(f_meas[9],3),
                       df=round(f_meas[10],3),
                       relchisq=round(f_meas[9]/f_meas[10],3))
    inf.cri.values<- rbind(inf.cri.values,new_values)
    i <- i+1
  }
}
#### Katsayilara ve indekslere baktik ###

min_srmr <- min(inf.cri.values$srmr)
min_gfi <- min(inf.cri.values$gfi)
min_agfi <- min(inf.cri.values$agfi)
min_cfi <- min(inf.cri.values$cfi)
min_nfi <- min(inf.cri.values$nfi)
min_nnfi <- min(inf.cri.values$nnfi)
min_ifi <- min(inf.cri.values$ifi)
min_rmsea <- min(inf.cri.values$rmsea)
min_relchisq <- min(inf.cri.values$relchisq)

max_srmr <- max(inf.cri.values$srmr)
max_gfi <- max(inf.cri.values$gfi)
max_agfi <- max(inf.cri.values$agfi)
max_cfi <- max(inf.cri.values$cfi)
max_nfi <- max(inf.cri.values$nfi)
max_nnfi <- max(inf.cri.values$nnfi)
max_ifi <- max(inf.cri.values$ifi)
max_rmsea <- max(inf.cri.values$rmsea)
max_relchisq <- max(inf.cri.values$relchisq)

mean_srmr <- mean(inf.cri.values$srmr)
mean_gfi <- mean(inf.cri.values$gfi)
mean_agfi <- mean(inf.cri.values$agfi)
mean_cfi <- mean(inf.cri.values$cfi)
mean_nfi <- mean(inf.cri.values$nfi)
mean_nnfi <- mean(inf.cri.values$nnfi)
mean_ifi <- mean(inf.cri.values$ifi)
mean_rmsea <- mean(inf.cri.values$rmsea)
mean_relchisq <- mean(inf.cri.values$relchisq)

sd_srmr <- sd(inf.cri.values$srmr)
sd_gfi <- sd(inf.cri.values$gfi)
sd_agfi <- sd(inf.cri.values$agfi)
sd_cfi <- sd(inf.cri.values$cfi)
sd_nfi <- sd(inf.cri.values$nfi)
sd_nnfi <- sd(inf.cri.values$nnfi)
sd_ifi <- sd(inf.cri.values$ifi)
sd_rmsea <- sd(inf.cri.values$rmsea)
sd_relchisq <- sd(inf.cri.values$relchisq)

min_values <- as.data.frame(c(min_srmr,min_gfi,min_agfi,min_cfi,
                min_nfi,min_nnfi,min_ifi,min_rmsea,min_relchisq))
max_values <- as.data.frame(c(max_srmr,max_gfi,max_agfi,max_cfi,
                max_nfi,max_nnfi,max_ifi,max_rmsea,max_relchisq))
mean_values <- as.data.frame(c(mean_srmr,mean_gfi,mean_agfi,mean_cfi,
                               mean_nfi,mean_nnfi,mean_ifi,mean_rmsea,mean_relchisq))
sd_values <- as.data.frame(c(sd_srmr,sd_gfi,sd_agfi,sd_cfi,
                             sd_nfi,sd_nnfi,sd_ifi,sd_rmsea,sd_relchisq))

desc_values <- cbind.data.frame(min_values,max_values,mean_values,sd_values)
colnames(desc_values) <- c("min","max","mean","sd")



remove(new_values);remove(baslangic); remove(bitis); remove(gecen_zaman)
remove(max_values);remove(mean_values);remove(min_values);remove(sd_values)
#hc algoritmasi ile baslayalim
{
  i <- 1
  sonuc_hc <- data.frame()
  empty <- data.frame()
  
  while (i<1001) {
    
    hc <- hc(data_list[[i]])[["arcs"]]
    empty <- matrix(nrow=(20-nrow(hc)),ncol=2)  
    colnames(empty) = colnames(hc)
    hc <- rbind.data.frame(hc,empty)
    
    birinci_satir <- paste(hc[1,1],hc[1,2])
    ikinci_satir <- paste(hc[2,1],hc[2,2])
    ucuncu_satir <- paste(hc[3,1],hc[3,2])
    dorduncu_satir <- paste(hc[4,1],hc[4,2])
    besinci_satir <- paste(hc[5,1],hc[5,2])
    altinci_satir <- paste(hc[6,1],hc[6,2])
    yedinci_satir <- paste(hc[7,1],hc[7,2])
    sekizinci_satir <- paste(hc[8,1],hc[8,2])
    dokuzuncu_satir <- paste(hc[9,1],hc[9,2])
    onuncu_satir <- paste(hc[10,1],hc[10,2])
    onbirinci_satir <- paste(hc[11,1],hc[11,2])
    onikinci_satir <- paste(hc[12,1],hc[12,2])
    onucuncu_satir <- paste(hc[13,1],hc[13,2])
    ondorduncu_satir <- paste(hc[14,1],hc[14,2])
    onbesinci_satir <- paste(hc[15,1],hc[15,2])
    onaltinci_satir <- paste(hc[16,1],hc[16,2])
    onyedinci_satir <- paste(hc[17,1],hc[17,2])
    onsekizinci_satir <- paste(hc[18,1],hc[18,2])
    ondokuzuncu_satir <- paste(hc[19,1],hc[19,2])
    yirminci_satir <- paste(hc[20,1],hc[20,2])
    yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                        dorduncu_satir,besinci_satir,altinci_satir,
                        yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                        onuncu_satir,onbirinci_satir,onikinci_satir,
                        onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                        onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                        ondokuzuncu_satir,yirminci_satir)
    sonuc_hc <- rbind.data.frame(sonuc_hc,yeni_satir)
    i <- i+1
    
  }
  say_hc <- c(sonuc_hc$birinci_satir,sonuc_hc$ikinci_satir,sonuc_hc$ucuncu_satir,sonuc_hc$dorduncu_satir,sonuc_hc$besinci_satir,sonuc_hc$altinci_satir,sonuc_hc$yedinci_satir,sonuc_hc$sekizinci_satir,sonuc_hc$dokuzuncu_satir,sonuc_hc$onuncu_satir,sonuc_hc$onbirinci_satir,sonuc_hc$onikinci_satir,sonuc_hc$onucuncu_satir,sonuc_hc$ondorduncu_satir,sonuc_hc$onbesinci_satir,sonuc_hc$onaltinci_satir,sonuc_hc$onyedinci_satir,sonuc_hc$onsekizinci_satir,sonuc_hc$ondokuzuncu_satir,sonuc_hc$yirminci_satir)
  
  say_hc <- table(say_hc)
  say_hc <- as.data.frame(say_hc)
}
################TABU########################


i <- 1
sonuc_tabu <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  tabu <- data.frame(tabu(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(tabu)),ncol=2)  
  colnames(empty) = colnames(tabu)
  tabu <- rbind.data.frame(tabu,empty)
  
  birinci_satir <- paste(tabu[1,1],tabu[1,2])
  ikinci_satir <- paste(tabu[2,1],tabu[2,2])
  ucuncu_satir <- paste(tabu[3,1],tabu[3,2])
  dorduncu_satir <- paste(tabu[4,1],tabu[4,2])
  besinci_satir <- paste(tabu[5,1],tabu[5,2])
  altinci_satir <- paste(tabu[6,1],tabu[6,2])
  yedinci_satir <- paste(tabu[7,1],tabu[7,2])
  sekizinci_satir <- paste(tabu[8,1],tabu[8,2])
  dokuzuncu_satir <- paste(tabu[9,1],tabu[9,2])
  onuncu_satir <- paste(tabu[10,1],tabu[10,2])
  onbirinci_satir <- paste(tabu[11,1],tabu[11,2])
  onikinci_satir <- paste(tabu[12,1],tabu[12,2])
  onucuncu_satir <- paste(tabu[13,1],tabu[13,2])
  ondorduncu_satir <- paste(tabu[14,1],tabu[14,2])
  onbesinci_satir <- paste(tabu[15,1],tabu[15,2])
  onaltinci_satir <- paste(tabu[16,1],tabu[16,2])
  onyedinci_satir <- paste(tabu[17,1],tabu[17,2])
  onsekizinci_satir <- paste(tabu[18,1],tabu[18,2])
  ondokuzuncu_satir <- paste(tabu[19,1],tabu[19,2])
  yirminci_satir <- paste(tabu[20,1],tabu[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_tabu <- rbind.data.frame(sonuc_tabu,yeni_satir)
  i <- i+1
  
}
say_tabu <- c(sonuc_tabu$birinci_satir,sonuc_tabu$ikinci_satir,sonuc_tabu$ucuncu_satir,sonuc_tabu$dorduncu_satir,sonuc_tabu$besinci_satir,sonuc_tabu$altinci_satir,sonuc_tabu$yedinci_satir,sonuc_tabu$sekizinci_satir,sonuc_tabu$dokuzuncu_satir,sonuc_tabu$onuncu_satir,sonuc_tabu$onbirinci_satir,sonuc_tabu$onikinci_satir,sonuc_tabu$onucuncu_satir,sonuc_tabu$ondorduncu_satir,sonuc_tabu$onbesinci_satir,sonuc_tabu$onaltinci_satir,sonuc_tabu$onyedinci_satir,sonuc_tabu$onsekizinci_satir,sonuc_tabu$ondokuzuncu_satir,sonuc_tabu$yirminci_satir)

say_tabu <- table(say_tabu)
say_tabu <- as.data.frame(say_tabu)


###################PC.STABLE#########################

i <- 1
sonuc_pc.stable <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  pc.stable <- data.frame(pc.stable(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(pc.stable)),ncol=2)  
  colnames(empty) = colnames(pc.stable)
  pc.stable <- rbind.data.frame(pc.stable,empty)
  
  birinci_satir <- paste(pc.stable[1,1],pc.stable[1,2])
  ikinci_satir <- paste(pc.stable[2,1],pc.stable[2,2])
  ucuncu_satir <- paste(pc.stable[3,1],pc.stable[3,2])
  dorduncu_satir <- paste(pc.stable[4,1],pc.stable[4,2])
  besinci_satir <- paste(pc.stable[5,1],pc.stable[5,2])
  altinci_satir <- paste(pc.stable[6,1],pc.stable[6,2])
  yedinci_satir <- paste(pc.stable[7,1],pc.stable[7,2])
  sekizinci_satir <- paste(pc.stable[8,1],pc.stable[8,2])
  dokuzuncu_satir <- paste(pc.stable[9,1],pc.stable[9,2])
  onuncu_satir <- paste(pc.stable[10,1],pc.stable[10,2])
  onbirinci_satir <- paste(pc.stable[11,1],pc.stable[11,2])
  onikinci_satir <- paste(pc.stable[12,1],pc.stable[12,2])
  onucuncu_satir <- paste(pc.stable[13,1],pc.stable[13,2])
  ondorduncu_satir <- paste(pc.stable[14,1],pc.stable[14,2])
  onbesinci_satir <- paste(pc.stable[15,1],pc.stable[15,2])
  onaltinci_satir <- paste(pc.stable[16,1],pc.stable[16,2])
  onyedinci_satir <- paste(pc.stable[17,1],pc.stable[17,2])
  onsekizinci_satir <- paste(pc.stable[18,1],pc.stable[18,2])
  ondokuzuncu_satir <- paste(pc.stable[19,1],pc.stable[19,2])
  yirminci_satir <- paste(pc.stable[20,1],pc.stable[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_pc.stable <- rbind.data.frame(sonuc_pc.stable,yeni_satir)
  i <- i+1
  
}
say_pc.stable <- c(sonuc_pc.stable$birinci_satir,sonuc_pc.stable$ikinci_satir,sonuc_pc.stable$ucuncu_satir,sonuc_pc.stable$dorduncu_satir,sonuc_pc.stable$besinci_satir,sonuc_pc.stable$altinci_satir,sonuc_pc.stable$yedinci_satir,sonuc_pc.stable$sekizinci_satir,sonuc_pc.stable$dokuzuncu_satir,sonuc_pc.stable$onuncu_satir,sonuc_pc.stable$onbirinci_satir,sonuc_pc.stable$onikinci_satir,sonuc_pc.stable$onucuncu_satir,sonuc_pc.stable$ondorduncu_satir,sonuc_pc.stable$onbesinci_satir,sonuc_pc.stable$onaltinci_satir,sonuc_pc.stable$onyedinci_satir,sonuc_pc.stable$onsekizinci_satir,sonuc_pc.stable$ondokuzuncu_satir,sonuc_pc.stable$yirminci_satir)

say_pc.stable <- table(say_pc.stable)
say_pc.stable <- as.data.frame(say_pc.stable)

######################GS###########################

i <- 1
sonuc_gs <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  gs <- data.frame(gs(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(gs)),ncol=2)  
  colnames(empty) = colnames(gs)
  gs <- rbind.data.frame(gs,empty)
  
  birinci_satir <- paste(gs[1,1],gs[1,2])
  ikinci_satir <- paste(gs[2,1],gs[2,2])
  ucuncu_satir <- paste(gs[3,1],gs[3,2])
  dorduncu_satir <- paste(gs[4,1],gs[4,2])
  besinci_satir <- paste(gs[5,1],gs[5,2])
  altinci_satir <- paste(gs[6,1],gs[6,2])
  yedinci_satir <- paste(gs[7,1],gs[7,2])
  sekizinci_satir <- paste(gs[8,1],gs[8,2])
  dokuzuncu_satir <- paste(gs[9,1],gs[9,2])
  onuncu_satir <- paste(gs[10,1],gs[10,2])
  onbirinci_satir <- paste(gs[11,1],gs[11,2])
  onikinci_satir <- paste(gs[12,1],gs[12,2])
  onucuncu_satir <- paste(gs[13,1],gs[13,2])
  ondorduncu_satir <- paste(gs[14,1],gs[14,2])
  onbesinci_satir <- paste(gs[15,1],gs[15,2])
  onaltinci_satir <- paste(gs[16,1],gs[16,2])
  onyedinci_satir <- paste(gs[17,1],gs[17,2])
  onsekizinci_satir <- paste(gs[18,1],gs[18,2])
  ondokuzuncu_satir <- paste(gs[19,1],gs[19,2])
  yirminci_satir <- paste(gs[20,1],gs[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_gs <- rbind.data.frame(sonuc_gs,yeni_satir)
  i <- i+1
  
}
say_gs <- c(sonuc_gs$birinci_satir,sonuc_gs$ikinci_satir,sonuc_gs$ucuncu_satir,sonuc_gs$dorduncu_satir,sonuc_gs$besinci_satir,sonuc_gs$altinci_satir,sonuc_gs$yedinci_satir,sonuc_gs$sekizinci_satir,sonuc_gs$dokuzuncu_satir,sonuc_gs$onuncu_satir,sonuc_gs$onbirinci_satir,sonuc_gs$onikinci_satir,sonuc_gs$onucuncu_satir,sonuc_gs$ondorduncu_satir,sonuc_gs$onbesinci_satir,sonuc_gs$onaltinci_satir,sonuc_gs$onyedinci_satir,sonuc_gs$onsekizinci_satir,sonuc_gs$ondokuzuncu_satir,sonuc_gs$yirminci_satir)

say_gs <- table(say_gs)
say_gs <- as.data.frame(say_gs)

############################]AMB##########################
i <- 1
sonuc_iamb <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  iamb <- data.frame(iamb(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(iamb)),ncol=2)  
  colnames(empty) = colnames(iamb)
  iamb <- rbind.data.frame(iamb,empty)
  
  birinci_satir <- paste(iamb[1,1],iamb[1,2])
  ikinci_satir <- paste(iamb[2,1],iamb[2,2])
  ucuncu_satir <- paste(iamb[3,1],iamb[3,2])
  dorduncu_satir <- paste(iamb[4,1],iamb[4,2])
  besinci_satir <- paste(iamb[5,1],iamb[5,2])
  altinci_satir <- paste(iamb[6,1],iamb[6,2])
  yedinci_satir <- paste(iamb[7,1],iamb[7,2])
  sekizinci_satir <- paste(iamb[8,1],iamb[8,2])
  dokuzuncu_satir <- paste(iamb[9,1],iamb[9,2])
  onuncu_satir <- paste(iamb[10,1],iamb[10,2])
  onbirinci_satir <- paste(iamb[11,1],iamb[11,2])
  onikinci_satir <- paste(iamb[12,1],iamb[12,2])
  onucuncu_satir <- paste(iamb[13,1],iamb[13,2])
  ondorduncu_satir <- paste(iamb[14,1],iamb[14,2])
  onbesinci_satir <- paste(iamb[15,1],iamb[15,2])
  onaltinci_satir <- paste(iamb[16,1],iamb[16,2])
  onyedinci_satir <- paste(iamb[17,1],iamb[17,2])
  onsekizinci_satir <- paste(iamb[18,1],iamb[18,2])
  ondokuzuncu_satir <- paste(iamb[19,1],iamb[19,2])
  yirminci_satir <- paste(iamb[20,1],iamb[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_iamb <- rbind.data.frame(sonuc_iamb,yeni_satir)
  i <- i+1
  
}
say_iamb <- c(sonuc_iamb$birinci_satir,sonuc_iamb$ikinci_satir,sonuc_iamb$ucuncu_satir,sonuc_iamb$dorduncu_satir,sonuc_iamb$besinci_satir,sonuc_iamb$altinci_satir,sonuc_iamb$yedinci_satir,sonuc_iamb$sekizinci_satir,sonuc_iamb$dokuzuncu_satir,sonuc_iamb$onuncu_satir,sonuc_iamb$onbirinci_satir,sonuc_iamb$onikinci_satir,sonuc_iamb$onucuncu_satir,sonuc_iamb$ondorduncu_satir,sonuc_iamb$onbesinci_satir,sonuc_iamb$onaltinci_satir,sonuc_iamb$onyedinci_satir,sonuc_iamb$onsekizinci_satir,sonuc_iamb$ondokuzuncu_satir,sonuc_iamb$yirminci_satir)

say_iamb <- table(say_iamb)
say_iamb <- as.data.frame(say_iamb)

######################FAST.IAMB######################################

i <- 1
sonuc_fast.iamb <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  fast.iamb <- data.frame(fast.iamb(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(fast.iamb)),ncol=2)  
  colnames(empty) = colnames(fast.iamb)
  fast.iamb <- rbind.data.frame(fast.iamb,empty)
  
  birinci_satir <- paste(fast.iamb[1,1],fast.iamb[1,2])
  ikinci_satir <- paste(fast.iamb[2,1],fast.iamb[2,2])
  ucuncu_satir <- paste(fast.iamb[3,1],fast.iamb[3,2])
  dorduncu_satir <- paste(fast.iamb[4,1],fast.iamb[4,2])
  besinci_satir <- paste(fast.iamb[5,1],fast.iamb[5,2])
  altinci_satir <- paste(fast.iamb[6,1],fast.iamb[6,2])
  yedinci_satir <- paste(fast.iamb[7,1],fast.iamb[7,2])
  sekizinci_satir <- paste(fast.iamb[8,1],fast.iamb[8,2])
  dokuzuncu_satir <- paste(fast.iamb[9,1],fast.iamb[9,2])
  onuncu_satir <- paste(fast.iamb[10,1],fast.iamb[10,2])
  onbirinci_satir <- paste(fast.iamb[11,1],fast.iamb[11,2])
  onikinci_satir <- paste(fast.iamb[12,1],fast.iamb[12,2])
  onucuncu_satir <- paste(fast.iamb[13,1],fast.iamb[13,2])
  ondorduncu_satir <- paste(fast.iamb[14,1],fast.iamb[14,2])
  onbesinci_satir <- paste(fast.iamb[15,1],fast.iamb[15,2])
  onaltinci_satir <- paste(fast.iamb[16,1],fast.iamb[16,2])
  onyedinci_satir <- paste(fast.iamb[17,1],fast.iamb[17,2])
  onsekizinci_satir <- paste(fast.iamb[18,1],fast.iamb[18,2])
  ondokuzuncu_satir <- paste(fast.iamb[19,1],fast.iamb[19,2])
  yirminci_satir <- paste(fast.iamb[20,1],fast.iamb[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_fast.iamb <- rbind.data.frame(sonuc_fast.iamb,yeni_satir)
  i <- i+1
  
}
say_fast.iamb <- c(sonuc_fast.iamb$birinci_satir,sonuc_fast.iamb$ikinci_satir,sonuc_fast.iamb$ucuncu_satir,sonuc_fast.iamb$dorduncu_satir,sonuc_fast.iamb$besinci_satir,sonuc_fast.iamb$altinci_satir,sonuc_fast.iamb$yedinci_satir,sonuc_fast.iamb$sekizinci_satir,sonuc_fast.iamb$dokuzuncu_satir,sonuc_fast.iamb$onuncu_satir,sonuc_fast.iamb$onbirinci_satir,sonuc_fast.iamb$onikinci_satir,sonuc_fast.iamb$onucuncu_satir,sonuc_fast.iamb$ondorduncu_satir,sonuc_fast.iamb$onbesinci_satir,sonuc_fast.iamb$onaltinci_satir,sonuc_fast.iamb$onyedinci_satir,sonuc_fast.iamb$onsekizinci_satir,sonuc_fast.iamb$ondokuzuncu_satir,sonuc_fast.iamb$yirminci_satir)

say_fast.iamb <- table(say_fast.iamb)
say_fast.iamb <- as.data.frame(say_fast.iamb)


#######################INTER.IAMB######################################
i <- 1
sonuc_inter.iamb <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  inter.iamb <- data.frame(inter.iamb(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(inter.iamb)),ncol=2)  
  colnames(empty) = colnames(inter.iamb)
  inter.iamb <- rbind.data.frame(inter.iamb,empty)
  
  birinci_satir <- paste(inter.iamb[1,1],inter.iamb[1,2])
  ikinci_satir <- paste(inter.iamb[2,1],inter.iamb[2,2])
  ucuncu_satir <- paste(inter.iamb[3,1],inter.iamb[3,2])
  dorduncu_satir <- paste(inter.iamb[4,1],inter.iamb[4,2])
  besinci_satir <- paste(inter.iamb[5,1],inter.iamb[5,2])
  altinci_satir <- paste(inter.iamb[6,1],inter.iamb[6,2])
  yedinci_satir <- paste(inter.iamb[7,1],inter.iamb[7,2])
  sekizinci_satir <- paste(inter.iamb[8,1],inter.iamb[8,2])
  dokuzuncu_satir <- paste(inter.iamb[9,1],inter.iamb[9,2])
  onuncu_satir <- paste(inter.iamb[10,1],inter.iamb[10,2])
  onbirinci_satir <- paste(inter.iamb[11,1],inter.iamb[11,2])
  onikinci_satir <- paste(inter.iamb[12,1],inter.iamb[12,2])
  onucuncu_satir <- paste(inter.iamb[13,1],inter.iamb[13,2])
  ondorduncu_satir <- paste(inter.iamb[14,1],inter.iamb[14,2])
  onbesinci_satir <- paste(inter.iamb[15,1],inter.iamb[15,2])
  onaltinci_satir <- paste(inter.iamb[16,1],inter.iamb[16,2])
  onyedinci_satir <- paste(inter.iamb[17,1],inter.iamb[17,2])
  onsekizinci_satir <- paste(inter.iamb[18,1],inter.iamb[18,2])
  ondokuzuncu_satir <- paste(inter.iamb[19,1],inter.iamb[19,2])
  yirminci_satir <- paste(inter.iamb[20,1],inter.iamb[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_inter.iamb <- rbind.data.frame(sonuc_inter.iamb,yeni_satir)
  i <- i+1
  
}
say_inter.iamb <- c(sonuc_inter.iamb$birinci_satir,sonuc_inter.iamb$ikinci_satir,sonuc_inter.iamb$ucuncu_satir,sonuc_inter.iamb$dorduncu_satir,sonuc_inter.iamb$besinci_satir,sonuc_inter.iamb$altinci_satir,sonuc_inter.iamb$yedinci_satir,sonuc_inter.iamb$sekizinci_satir,sonuc_inter.iamb$dokuzuncu_satir,sonuc_inter.iamb$onuncu_satir,sonuc_inter.iamb$onbirinci_satir,sonuc_inter.iamb$onikinci_satir,sonuc_inter.iamb$onucuncu_satir,sonuc_inter.iamb$ondorduncu_satir,sonuc_inter.iamb$onbesinci_satir,sonuc_inter.iamb$onaltinci_satir,sonuc_inter.iamb$onyedinci_satir,sonuc_inter.iamb$onsekizinci_satir,sonuc_inter.iamb$ondokuzuncu_satir,sonuc_inter.iamb$yirminci_satir)

say_inter.iamb <- table(say_inter.iamb)
say_inter.iamb <- as.data.frame(say_inter.iamb)


############################]AMB.FDR################################

i <- 1
sonuc_iamb.fdr <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  iamb.fdr <- data.frame(iamb.fdr(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(iamb.fdr)),ncol=2)  
  colnames(empty) = colnames(iamb.fdr)
  iamb.fdr <- rbind.data.frame(iamb.fdr,empty)
  
  birinci_satir <- paste(iamb.fdr[1,1],iamb.fdr[1,2])
  ikinci_satir <- paste(iamb.fdr[2,1],iamb.fdr[2,2])
  ucuncu_satir <- paste(iamb.fdr[3,1],iamb.fdr[3,2])
  dorduncu_satir <- paste(iamb.fdr[4,1],iamb.fdr[4,2])
  besinci_satir <- paste(iamb.fdr[5,1],iamb.fdr[5,2])
  altinci_satir <- paste(iamb.fdr[6,1],iamb.fdr[6,2])
  yedinci_satir <- paste(iamb.fdr[7,1],iamb.fdr[7,2])
  sekizinci_satir <- paste(iamb.fdr[8,1],iamb.fdr[8,2])
  dokuzuncu_satir <- paste(iamb.fdr[9,1],iamb.fdr[9,2])
  onuncu_satir <- paste(iamb.fdr[10,1],iamb.fdr[10,2])
  onbirinci_satir <- paste(iamb.fdr[11,1],iamb.fdr[11,2])
  onikinci_satir <- paste(iamb.fdr[12,1],iamb.fdr[12,2])
  onucuncu_satir <- paste(iamb.fdr[13,1],iamb.fdr[13,2])
  ondorduncu_satir <- paste(iamb.fdr[14,1],iamb.fdr[14,2])
  onbesinci_satir <- paste(iamb.fdr[15,1],iamb.fdr[15,2])
  onaltinci_satir <- paste(iamb.fdr[16,1],iamb.fdr[16,2])
  onyedinci_satir <- paste(iamb.fdr[17,1],iamb.fdr[17,2])
  onsekizinci_satir <- paste(iamb.fdr[18,1],iamb.fdr[18,2])
  ondokuzuncu_satir <- paste(iamb.fdr[19,1],iamb.fdr[19,2])
  yirminci_satir <- paste(iamb.fdr[20,1],iamb.fdr[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_iamb.fdr <- rbind.data.frame(sonuc_iamb.fdr,yeni_satir)
  i <- i+1
  
}
say_iamb.fdr <- c(sonuc_iamb.fdr$birinci_satir,sonuc_iamb.fdr$ikinci_satir,sonuc_iamb.fdr$ucuncu_satir,sonuc_iamb.fdr$dorduncu_satir,sonuc_iamb.fdr$besinci_satir,sonuc_iamb.fdr$altinci_satir,sonuc_iamb.fdr$yedinci_satir,sonuc_iamb.fdr$sekizinci_satir,sonuc_iamb.fdr$dokuzuncu_satir,sonuc_iamb.fdr$onuncu_satir,sonuc_iamb.fdr$onbirinci_satir,sonuc_iamb.fdr$onikinci_satir,sonuc_iamb.fdr$onucuncu_satir,sonuc_iamb.fdr$ondorduncu_satir,sonuc_iamb.fdr$onbesinci_satir,sonuc_iamb.fdr$onaltinci_satir,sonuc_iamb.fdr$onyedinci_satir,sonuc_iamb.fdr$onsekizinci_satir,sonuc_iamb.fdr$ondokuzuncu_satir,sonuc_iamb.fdr$yirminci_satir)

say_iamb.fdr <- table(say_iamb.fdr)
say_iamb.fdr <- as.data.frame(say_iamb.fdr)


#######################MMPC##################################

i <- 1
sonuc_mmpc <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  mmpc <- data.frame(mmpc(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(mmpc)),ncol=2)  
  colnames(empty) = colnames(mmpc)
  mmpc <- rbind.data.frame(mmpc,empty)
  
  birinci_satir <- paste(mmpc[1,1],mmpc[1,2])
  ikinci_satir <- paste(mmpc[2,1],mmpc[2,2])
  ucuncu_satir <- paste(mmpc[3,1],mmpc[3,2])
  dorduncu_satir <- paste(mmpc[4,1],mmpc[4,2])
  besinci_satir <- paste(mmpc[5,1],mmpc[5,2])
  altinci_satir <- paste(mmpc[6,1],mmpc[6,2])
  yedinci_satir <- paste(mmpc[7,1],mmpc[7,2])
  sekizinci_satir <- paste(mmpc[8,1],mmpc[8,2])
  dokuzuncu_satir <- paste(mmpc[9,1],mmpc[9,2])
  onuncu_satir <- paste(mmpc[10,1],mmpc[10,2])
  onbirinci_satir <- paste(mmpc[11,1],mmpc[11,2])
  onikinci_satir <- paste(mmpc[12,1],mmpc[12,2])
  onucuncu_satir <- paste(mmpc[13,1],mmpc[13,2])
  ondorduncu_satir <- paste(mmpc[14,1],mmpc[14,2])
  onbesinci_satir <- paste(mmpc[15,1],mmpc[15,2])
  onaltinci_satir <- paste(mmpc[16,1],mmpc[16,2])
  onyedinci_satir <- paste(mmpc[17,1],mmpc[17,2])
  onsekizinci_satir <- paste(mmpc[18,1],mmpc[18,2])
  ondokuzuncu_satir <- paste(mmpc[19,1],mmpc[19,2])
  yirminci_satir <- paste(mmpc[20,1],mmpc[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_mmpc <- rbind.data.frame(sonuc_mmpc,yeni_satir)
  i <- i+1
  
}
say_mmpc <- c(sonuc_mmpc$birinci_satir,sonuc_mmpc$ikinci_satir,sonuc_mmpc$ucuncu_satir,sonuc_mmpc$dorduncu_satir,sonuc_mmpc$besinci_satir,sonuc_mmpc$altinci_satir,sonuc_mmpc$yedinci_satir,sonuc_mmpc$sekizinci_satir,sonuc_mmpc$dokuzuncu_satir,sonuc_mmpc$onuncu_satir,sonuc_mmpc$onbirinci_satir,sonuc_mmpc$onikinci_satir,sonuc_mmpc$onucuncu_satir,sonuc_mmpc$ondorduncu_satir,sonuc_mmpc$onbesinci_satir,sonuc_mmpc$onaltinci_satir,sonuc_mmpc$onyedinci_satir,sonuc_mmpc$onsekizinci_satir,sonuc_mmpc$ondokuzuncu_satir,sonuc_mmpc$yirminci_satir)

say_mmpc <- table(say_mmpc)
say_mmpc <- as.data.frame(say_mmpc)





#########################S].H]TON.PC###############################

i <- 1
sonuc_si.hiton.pc <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  si.hiton.pc <- data.frame(si.hiton.pc(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(si.hiton.pc)),ncol=2)  
  colnames(empty) = colnames(si.hiton.pc)
  si.hiton.pc <- rbind.data.frame(si.hiton.pc,empty)
  
  birinci_satir <- paste(si.hiton.pc[1,1],si.hiton.pc[1,2])
  ikinci_satir <- paste(si.hiton.pc[2,1],si.hiton.pc[2,2])
  ucuncu_satir <- paste(si.hiton.pc[3,1],si.hiton.pc[3,2])
  dorduncu_satir <- paste(si.hiton.pc[4,1],si.hiton.pc[4,2])
  besinci_satir <- paste(si.hiton.pc[5,1],si.hiton.pc[5,2])
  altinci_satir <- paste(si.hiton.pc[6,1],si.hiton.pc[6,2])
  yedinci_satir <- paste(si.hiton.pc[7,1],si.hiton.pc[7,2])
  sekizinci_satir <- paste(si.hiton.pc[8,1],si.hiton.pc[8,2])
  dokuzuncu_satir <- paste(si.hiton.pc[9,1],si.hiton.pc[9,2])
  onuncu_satir <- paste(si.hiton.pc[10,1],si.hiton.pc[10,2])
  onbirinci_satir <- paste(si.hiton.pc[11,1],si.hiton.pc[11,2])
  onikinci_satir <- paste(si.hiton.pc[12,1],si.hiton.pc[12,2])
  onucuncu_satir <- paste(si.hiton.pc[13,1],si.hiton.pc[13,2])
  ondorduncu_satir <- paste(si.hiton.pc[14,1],si.hiton.pc[14,2])
  onbesinci_satir <- paste(si.hiton.pc[15,1],si.hiton.pc[15,2])
  onaltinci_satir <- paste(si.hiton.pc[16,1],si.hiton.pc[16,2])
  onyedinci_satir <- paste(si.hiton.pc[17,1],si.hiton.pc[17,2])
  onsekizinci_satir <- paste(si.hiton.pc[18,1],si.hiton.pc[18,2])
  ondokuzuncu_satir <- paste(si.hiton.pc[19,1],si.hiton.pc[19,2])
  yirminci_satir <- paste(si.hiton.pc[20,1],si.hiton.pc[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_si.hiton.pc <- rbind.data.frame(sonuc_si.hiton.pc,yeni_satir)
  i <- i+1
  
}
say_si.hiton.pc <- c(sonuc_si.hiton.pc$birinci_satir,sonuc_si.hiton.pc$ikinci_satir,sonuc_si.hiton.pc$ucuncu_satir,sonuc_si.hiton.pc$dorduncu_satir,sonuc_si.hiton.pc$besinci_satir,sonuc_si.hiton.pc$altinci_satir,sonuc_si.hiton.pc$yedinci_satir,sonuc_si.hiton.pc$sekizinci_satir,sonuc_si.hiton.pc$dokuzuncu_satir,sonuc_si.hiton.pc$onuncu_satir,sonuc_si.hiton.pc$onbirinci_satir,sonuc_si.hiton.pc$onikinci_satir,sonuc_si.hiton.pc$onucuncu_satir,sonuc_si.hiton.pc$ondorduncu_satir,sonuc_si.hiton.pc$onbesinci_satir,sonuc_si.hiton.pc$onaltinci_satir,sonuc_si.hiton.pc$onyedinci_satir,sonuc_si.hiton.pc$onsekizinci_satir,sonuc_si.hiton.pc$ondokuzuncu_satir,sonuc_si.hiton.pc$yirminci_satir)

say_si.hiton.pc <- table(say_si.hiton.pc)
say_si.hiton.pc <- as.data.frame(say_si.hiton.pc)


##########################hpc##################################

i <- 1
sonuc_hpc <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  hpc <- data.frame(hpc(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(hpc)),ncol=2)  
  colnames(empty) = colnames(hpc)
  hpc <- rbind.data.frame(hpc,empty)
  
  birinci_satir <- paste(hpc[1,1],hpc[1,2])
  ikinci_satir <- paste(hpc[2,1],hpc[2,2])
  ucuncu_satir <- paste(hpc[3,1],hpc[3,2])
  dorduncu_satir <- paste(hpc[4,1],hpc[4,2])
  besinci_satir <- paste(hpc[5,1],hpc[5,2])
  altinci_satir <- paste(hpc[6,1],hpc[6,2])
  yedinci_satir <- paste(hpc[7,1],hpc[7,2])
  sekizinci_satir <- paste(hpc[8,1],hpc[8,2])
  dokuzuncu_satir <- paste(hpc[9,1],hpc[9,2])
  onuncu_satir <- paste(hpc[10,1],hpc[10,2])
  onbirinci_satir <- paste(hpc[11,1],hpc[11,2])
  onikinci_satir <- paste(hpc[12,1],hpc[12,2])
  onucuncu_satir <- paste(hpc[13,1],hpc[13,2])
  ondorduncu_satir <- paste(hpc[14,1],hpc[14,2])
  onbesinci_satir <- paste(hpc[15,1],hpc[15,2])
  onaltinci_satir <- paste(hpc[16,1],hpc[16,2])
  onyedinci_satir <- paste(hpc[17,1],hpc[17,2])
  onsekizinci_satir <- paste(hpc[18,1],hpc[18,2])
  ondokuzuncu_satir <- paste(hpc[19,1],hpc[19,2])
  yirminci_satir <- paste(hpc[20,1],hpc[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_hpc <- rbind.data.frame(sonuc_hpc,yeni_satir)
  i <- i+1
  
}
say_hpc <- c(sonuc_hpc$birinci_satir,sonuc_hpc$ikinci_satir,sonuc_hpc$ucuncu_satir,sonuc_hpc$dorduncu_satir,sonuc_hpc$besinci_satir,sonuc_hpc$altinci_satir,sonuc_hpc$yedinci_satir,sonuc_hpc$sekizinci_satir,sonuc_hpc$dokuzuncu_satir,sonuc_hpc$onuncu_satir,sonuc_hpc$onbirinci_satir,sonuc_hpc$onikinci_satir,sonuc_hpc$onucuncu_satir,sonuc_hpc$ondorduncu_satir,sonuc_hpc$onbesinci_satir,sonuc_hpc$onaltinci_satir,sonuc_hpc$onyedinci_satir,sonuc_hpc$onsekizinci_satir,sonuc_hpc$ondokuzuncu_satir,sonuc_hpc$yirminci_satir)

say_hpc <- table(say_hpc)
say_hpc <- as.data.frame(say_hpc)


######################rsmax2###############################



i <- 1
sonuc_rsmax2 <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  rsmax2 <- data.frame(rsmax2(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(rsmax2)),ncol=2)  
  colnames(empty) = colnames(rsmax2)
  rsmax2 <- rbind.data.frame(rsmax2,empty)
  
  birinci_satir <- paste(rsmax2[1,1],rsmax2[1,2])
  ikinci_satir <- paste(rsmax2[2,1],rsmax2[2,2])
  ucuncu_satir <- paste(rsmax2[3,1],rsmax2[3,2])
  dorduncu_satir <- paste(rsmax2[4,1],rsmax2[4,2])
  besinci_satir <- paste(rsmax2[5,1],rsmax2[5,2])
  altinci_satir <- paste(rsmax2[6,1],rsmax2[6,2])
  yedinci_satir <- paste(rsmax2[7,1],rsmax2[7,2])
  sekizinci_satir <- paste(rsmax2[8,1],rsmax2[8,2])
  dokuzuncu_satir <- paste(rsmax2[9,1],rsmax2[9,2])
  onuncu_satir <- paste(rsmax2[10,1],rsmax2[10,2])
  onbirinci_satir <- paste(rsmax2[11,1],rsmax2[11,2])
  onikinci_satir <- paste(rsmax2[12,1],rsmax2[12,2])
  onucuncu_satir <- paste(rsmax2[13,1],rsmax2[13,2])
  ondorduncu_satir <- paste(rsmax2[14,1],rsmax2[14,2])
  onbesinci_satir <- paste(rsmax2[15,1],rsmax2[15,2])
  onaltinci_satir <- paste(rsmax2[16,1],rsmax2[16,2])
  onyedinci_satir <- paste(rsmax2[17,1],rsmax2[17,2])
  onsekizinci_satir <- paste(rsmax2[18,1],rsmax2[18,2])
  ondokuzuncu_satir <- paste(rsmax2[19,1],rsmax2[19,2])
  yirminci_satir <- paste(rsmax2[20,1],rsmax2[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_rsmax2 <- rbind.data.frame(sonuc_rsmax2,yeni_satir)
  i <- i+1
  
}
say_rsmax2 <- c(sonuc_rsmax2$birinci_satir,sonuc_rsmax2$ikinci_satir,sonuc_rsmax2$ucuncu_satir,sonuc_rsmax2$dorduncu_satir,sonuc_rsmax2$besinci_satir,sonuc_rsmax2$altinci_satir,sonuc_rsmax2$yedinci_satir,sonuc_rsmax2$sekizinci_satir,sonuc_rsmax2$dokuzuncu_satir,sonuc_rsmax2$onuncu_satir,sonuc_rsmax2$onbirinci_satir,sonuc_rsmax2$onikinci_satir,sonuc_rsmax2$onucuncu_satir,sonuc_rsmax2$ondorduncu_satir,sonuc_rsmax2$onbesinci_satir,sonuc_rsmax2$onaltinci_satir,sonuc_rsmax2$onyedinci_satir,sonuc_rsmax2$onsekizinci_satir,sonuc_rsmax2$ondokuzuncu_satir,sonuc_rsmax2$yirminci_satir)

say_rsmax2 <- table(say_rsmax2)
say_rsmax2 <- as.data.frame(say_rsmax2)



#######################mmhc######################################

i <- 1
sonuc_mmhc <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  mmhc <- data.frame(mmhc(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(mmhc)),ncol=2)  
  colnames(empty) = colnames(mmhc)
  mmhc <- rbind.data.frame(mmhc,empty)
  
  birinci_satir <- paste(mmhc[1,1],mmhc[1,2])
  ikinci_satir <- paste(mmhc[2,1],mmhc[2,2])
  ucuncu_satir <- paste(mmhc[3,1],mmhc[3,2])
  dorduncu_satir <- paste(mmhc[4,1],mmhc[4,2])
  besinci_satir <- paste(mmhc[5,1],mmhc[5,2])
  altinci_satir <- paste(mmhc[6,1],mmhc[6,2])
  yedinci_satir <- paste(mmhc[7,1],mmhc[7,2])
  sekizinci_satir <- paste(mmhc[8,1],mmhc[8,2])
  dokuzuncu_satir <- paste(mmhc[9,1],mmhc[9,2])
  onuncu_satir <- paste(mmhc[10,1],mmhc[10,2])
  onbirinci_satir <- paste(mmhc[11,1],mmhc[11,2])
  onikinci_satir <- paste(mmhc[12,1],mmhc[12,2])
  onucuncu_satir <- paste(mmhc[13,1],mmhc[13,2])
  ondorduncu_satir <- paste(mmhc[14,1],mmhc[14,2])
  onbesinci_satir <- paste(mmhc[15,1],mmhc[15,2])
  onaltinci_satir <- paste(mmhc[16,1],mmhc[16,2])
  onyedinci_satir <- paste(mmhc[17,1],mmhc[17,2])
  onsekizinci_satir <- paste(mmhc[18,1],mmhc[18,2])
  ondokuzuncu_satir <- paste(mmhc[19,1],mmhc[19,2])
  yirminci_satir <- paste(mmhc[20,1],mmhc[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_mmhc <- rbind.data.frame(sonuc_mmhc,yeni_satir)
  i <- i+1
  
}
say_mmhc <- c(sonuc_mmhc$birinci_satir,sonuc_mmhc$ikinci_satir,sonuc_mmhc$ucuncu_satir,sonuc_mmhc$dorduncu_satir,sonuc_mmhc$besinci_satir,sonuc_mmhc$altinci_satir,sonuc_mmhc$yedinci_satir,sonuc_mmhc$sekizinci_satir,sonuc_mmhc$dokuzuncu_satir,sonuc_mmhc$onuncu_satir,sonuc_mmhc$onbirinci_satir,sonuc_mmhc$onikinci_satir,sonuc_mmhc$onucuncu_satir,sonuc_mmhc$ondorduncu_satir,sonuc_mmhc$onbesinci_satir,sonuc_mmhc$onaltinci_satir,sonuc_mmhc$onyedinci_satir,sonuc_mmhc$onsekizinci_satir,sonuc_mmhc$ondokuzuncu_satir,sonuc_mmhc$yirminci_satir)

say_mmhc <- table(say_mmhc)
say_mmhc <- as.data.frame(say_mmhc)




###########################h2pc###############################

i <- 1
sonuc_h2pc <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  h2pc <- data.frame(h2pc(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(h2pc)),ncol=2)  
  colnames(empty) = colnames(h2pc)
  h2pc <- rbind.data.frame(h2pc,empty)
  
  birinci_satir <- paste(h2pc[1,1],h2pc[1,2])
  ikinci_satir <- paste(h2pc[2,1],h2pc[2,2])
  ucuncu_satir <- paste(h2pc[3,1],h2pc[3,2])
  dorduncu_satir <- paste(h2pc[4,1],h2pc[4,2])
  besinci_satir <- paste(h2pc[5,1],h2pc[5,2])
  altinci_satir <- paste(h2pc[6,1],h2pc[6,2])
  yedinci_satir <- paste(h2pc[7,1],h2pc[7,2])
  sekizinci_satir <- paste(h2pc[8,1],h2pc[8,2])
  dokuzuncu_satir <- paste(h2pc[9,1],h2pc[9,2])
  onuncu_satir <- paste(h2pc[10,1],h2pc[10,2])
  onbirinci_satir <- paste(h2pc[11,1],h2pc[11,2])
  onikinci_satir <- paste(h2pc[12,1],h2pc[12,2])
  onucuncu_satir <- paste(h2pc[13,1],h2pc[13,2])
  ondorduncu_satir <- paste(h2pc[14,1],h2pc[14,2])
  onbesinci_satir <- paste(h2pc[15,1],h2pc[15,2])
  onaltinci_satir <- paste(h2pc[16,1],h2pc[16,2])
  onyedinci_satir <- paste(h2pc[17,1],h2pc[17,2])
  onsekizinci_satir <- paste(h2pc[18,1],h2pc[18,2])
  ondokuzuncu_satir <- paste(h2pc[19,1],h2pc[19,2])
  yirminci_satir <- paste(h2pc[20,1],h2pc[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_h2pc <- rbind.data.frame(sonuc_h2pc,yeni_satir)
  i <- i+1
  
}
say_h2pc <- c(sonuc_h2pc$birinci_satir,sonuc_h2pc$ikinci_satir,sonuc_h2pc$ucuncu_satir,sonuc_h2pc$dorduncu_satir,sonuc_h2pc$besinci_satir,sonuc_h2pc$altinci_satir,sonuc_h2pc$yedinci_satir,sonuc_h2pc$sekizinci_satir,sonuc_h2pc$dokuzuncu_satir,sonuc_h2pc$onuncu_satir,sonuc_h2pc$onbirinci_satir,sonuc_h2pc$onikinci_satir,sonuc_h2pc$onucuncu_satir,sonuc_h2pc$ondorduncu_satir,sonuc_h2pc$onbesinci_satir,sonuc_h2pc$onaltinci_satir,sonuc_h2pc$onyedinci_satir,sonuc_h2pc$onsekizinci_satir,sonuc_h2pc$ondokuzuncu_satir,sonuc_h2pc$yirminci_satir)

say_h2pc <- table(say_h2pc)
say_h2pc <- as.data.frame(say_h2pc)

##############################aracne#######################

i <- 1
sonuc_aracne <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  aracne <- data.frame(aracne(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(aracne)),ncol=2)  
  colnames(empty) = colnames(aracne)
  aracne <- rbind.data.frame(aracne,empty)
  
  birinci_satir <- paste(aracne[1,1],aracne[1,2])
  ikinci_satir <- paste(aracne[2,1],aracne[2,2])
  ucuncu_satir <- paste(aracne[3,1],aracne[3,2])
  dorduncu_satir <- paste(aracne[4,1],aracne[4,2])
  besinci_satir <- paste(aracne[5,1],aracne[5,2])
  altinci_satir <- paste(aracne[6,1],aracne[6,2])
  yedinci_satir <- paste(aracne[7,1],aracne[7,2])
  sekizinci_satir <- paste(aracne[8,1],aracne[8,2])
  dokuzuncu_satir <- paste(aracne[9,1],aracne[9,2])
  onuncu_satir <- paste(aracne[10,1],aracne[10,2])
  onbirinci_satir <- paste(aracne[11,1],aracne[11,2])
  onikinci_satir <- paste(aracne[12,1],aracne[12,2])
  onucuncu_satir <- paste(aracne[13,1],aracne[13,2])
  ondorduncu_satir <- paste(aracne[14,1],aracne[14,2])
  onbesinci_satir <- paste(aracne[15,1],aracne[15,2])
  onaltinci_satir <- paste(aracne[16,1],aracne[16,2])
  onyedinci_satir <- paste(aracne[17,1],aracne[17,2])
  onsekizinci_satir <- paste(aracne[18,1],aracne[18,2])
  ondokuzuncu_satir <- paste(aracne[19,1],aracne[19,2])
  yirminci_satir <- paste(aracne[20,1],aracne[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_aracne <- rbind.data.frame(sonuc_aracne,yeni_satir)
  i <- i+1
  
}
say_aracne <- c(sonuc_aracne$birinci_satir,sonuc_aracne$ikinci_satir,sonuc_aracne$ucuncu_satir,sonuc_aracne$dorduncu_satir,sonuc_aracne$besinci_satir,sonuc_aracne$altinci_satir,sonuc_aracne$yedinci_satir,sonuc_aracne$sekizinci_satir,sonuc_aracne$dokuzuncu_satir,sonuc_aracne$onuncu_satir,sonuc_aracne$onbirinci_satir,sonuc_aracne$onikinci_satir,sonuc_aracne$onucuncu_satir,sonuc_aracne$ondorduncu_satir,sonuc_aracne$onbesinci_satir,sonuc_aracne$onaltinci_satir,sonuc_aracne$onyedinci_satir,sonuc_aracne$onsekizinci_satir,sonuc_aracne$ondokuzuncu_satir,sonuc_aracne$yirminci_satir)

say_aracne <- table(say_aracne)
say_aracne <- as.data.frame(say_aracne)


###############################chow liu##################################

i <- 1
sonuc_chow.liu <- data.frame()
empty <- data.frame()

while (i<1001) {
  
  chow.liu <- data.frame(chow.liu(data_list[[i]])[["arcs"]])
  empty <- matrix(nrow=(20-nrow(chow.liu)),ncol=2)  
  colnames(empty) = colnames(chow.liu)
  chow.liu <- rbind.data.frame(chow.liu,empty)
  
  birinci_satir <- paste(chow.liu[1,1],chow.liu[1,2])
  ikinci_satir <- paste(chow.liu[2,1],chow.liu[2,2])
  ucuncu_satir <- paste(chow.liu[3,1],chow.liu[3,2])
  dorduncu_satir <- paste(chow.liu[4,1],chow.liu[4,2])
  besinci_satir <- paste(chow.liu[5,1],chow.liu[5,2])
  altinci_satir <- paste(chow.liu[6,1],chow.liu[6,2])
  yedinci_satir <- paste(chow.liu[7,1],chow.liu[7,2])
  sekizinci_satir <- paste(chow.liu[8,1],chow.liu[8,2])
  dokuzuncu_satir <- paste(chow.liu[9,1],chow.liu[9,2])
  onuncu_satir <- paste(chow.liu[10,1],chow.liu[10,2])
  onbirinci_satir <- paste(chow.liu[11,1],chow.liu[11,2])
  onikinci_satir <- paste(chow.liu[12,1],chow.liu[12,2])
  onucuncu_satir <- paste(chow.liu[13,1],chow.liu[13,2])
  ondorduncu_satir <- paste(chow.liu[14,1],chow.liu[14,2])
  onbesinci_satir <- paste(chow.liu[15,1],chow.liu[15,2])
  onaltinci_satir <- paste(chow.liu[16,1],chow.liu[16,2])
  onyedinci_satir <- paste(chow.liu[17,1],chow.liu[17,2])
  onsekizinci_satir <- paste(chow.liu[18,1],chow.liu[18,2])
  ondokuzuncu_satir <- paste(chow.liu[19,1],chow.liu[19,2])
  yirminci_satir <- paste(chow.liu[20,1],chow.liu[20,2])
  yeni_satir <- cbind(birinci_satir,ikinci_satir,ucuncu_satir,
                      dorduncu_satir,besinci_satir,altinci_satir,
                      yedinci_satir,sekizinci_satir,dokuzuncu_satir,
                      onuncu_satir,onbirinci_satir,onikinci_satir,
                      onucuncu_satir,ondorduncu_satir,onbesinci_satir,
                      onaltinci_satir,onyedinci_satir,onsekizinci_satir,
                      ondokuzuncu_satir,yirminci_satir)
  sonuc_chow.liu <- rbind.data.frame(sonuc_chow.liu,yeni_satir)
  i <- i+1
  
}
say_chow.liu <- c(sonuc_chow.liu$birinci_satir,sonuc_chow.liu$ikinci_satir,sonuc_chow.liu$ucuncu_satir,sonuc_chow.liu$dorduncu_satir,sonuc_chow.liu$besinci_satir,sonuc_chow.liu$altinci_satir,sonuc_chow.liu$yedinci_satir,sonuc_chow.liu$sekizinci_satir,sonuc_chow.liu$dokuzuncu_satir,sonuc_chow.liu$onuncu_satir,sonuc_chow.liu$onbirinci_satir,sonuc_chow.liu$onikinci_satir,sonuc_chow.liu$onucuncu_satir,sonuc_chow.liu$ondorduncu_satir,sonuc_chow.liu$onbesinci_satir,sonuc_chow.liu$onaltinci_satir,sonuc_chow.liu$onyedinci_satir,sonuc_chow.liu$onsekizinci_satir,sonuc_chow.liu$ondokuzuncu_satir,sonuc_chow.liu$yirminci_satir)

say_chow.liu <- table(say_chow.liu)
say_chow.liu <- as.data.frame(say_chow.liu)

#####Sonuclari excele yazdir####
empty <- matrix(nrow=(21-nrow(say_fast.iamb)),ncol=2) 
colnames(empty) = colnames(say_fast.iamb)
say_fast.iamb <- rbind.data.frame(say_fast.iamb,empty)

empty <- matrix(nrow=(21-nrow(say_gs)),ncol=2) 
colnames(empty) = colnames(say_gs)
say_gs <- rbind.data.frame(say_gs,empty)

empty <- matrix(nrow=(21-nrow(say_h2pc)),ncol=2) 
colnames(empty) = colnames(say_h2pc)
say_h2pc <- rbind.data.frame(say_h2pc,empty)

empty <- matrix(nrow=(21-nrow(say_hc)),ncol=2) 
colnames(empty) = colnames(say_hc)
say_hc <- rbind.data.frame(say_hc,empty)

empty <- matrix(nrow=(21-nrow(say_hpc)),ncol=2) 
colnames(empty) = colnames(say_hpc)
say_hpc <- rbind.data.frame(say_hpc,empty)

empty <- matrix(nrow=(21-nrow(say_iamb)),ncol=2) 
colnames(empty) = colnames(say_iamb)
say_iamb <- rbind.data.frame(say_iamb,empty)

empty <- matrix(nrow=(21-nrow(say_iamb.fdr)),ncol=2) 
colnames(empty) = colnames(say_iamb.fdr)
say_iamb.fdr <- rbind.data.frame(say_iamb.fdr,empty)

empty <- matrix(nrow=(21-nrow(say_inter.iamb)),ncol=2) 
colnames(empty) = colnames(say_inter.iamb)
say_inter.iamb <- rbind.data.frame(say_inter.iamb,empty)

empty <- matrix(nrow=(21-nrow(say_mmhc)),ncol=2) 
colnames(empty) = colnames(say_mmhc)
say_mmhc <- rbind.data.frame(say_mmhc,empty)

empty <- matrix(nrow=(21-nrow(say_mmpc)),ncol=2) 
colnames(empty) = colnames(say_mmpc)
say_mmpc <- rbind.data.frame(say_mmpc,empty)

empty <- matrix(nrow=(21-nrow(say_pc.stable)),ncol=2) 
colnames(empty) = colnames(say_pc.stable)
say_pc.stable <- rbind.data.frame(say_pc.stable,empty)

empty <- matrix(nrow=(21-nrow(say_rsmax2)),ncol=2) 
colnames(empty) = colnames(say_rsmax2)
say_rsmax2 <- rbind.data.frame(say_rsmax2,empty)

empty <- matrix(nrow=(21-nrow(say_si.hiton.pc)),ncol=2) 
colnames(empty) = colnames(say_si.hiton.pc)
say_si.hiton.pc <- rbind.data.frame(say_si.hiton.pc,empty)

empty <- matrix(nrow=(21-nrow(say_tabu)),ncol=2) 
colnames(empty) = colnames(say_tabu)
say_tabu <- rbind.data.frame(say_tabu,empty)

empty <- matrix(nrow=(21-nrow(say_aracne)),ncol=2) 
colnames(empty) = colnames(say_aracne)
say_aracne <- rbind.data.frame(say_aracne,empty)

empty <- matrix(nrow=(21-nrow(say_chow.liu)),ncol=2) 
colnames(empty) = colnames(say_chow.liu)
say_chow.liu <- rbind.data.frame(say_chow.liu,empty)

say_genel <- cbind.data.frame(say_fast.iamb,say_gs,say_h2pc,say_hc,
                              say_hpc,say_iamb,say_iamb.fdr,say_inter.iamb,
                              say_mmhc,say_mmpc,say_pc.stable,say_rsmax2,
                              say_si.hiton.pc,say_tabu,say_aracne,say_chow.liu)

library(writexl)
write_xlsx(say_genel,"D:/Makaleler/SEM Simulasyon/Yeni Analizler/say_genel_add.xlsx")






















































##### Veri setinin SEM indekslerine gore uygun olup olmadigina bak####
beep(sound = 8)