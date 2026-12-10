libname vpa ".";

/*资料整理*/
data vpa.data;
set vpa.rawdata;
label VAR1="条码号"	VAR2="姓名"	VAR3="病人性别"	VAR4="病人年龄"VAR5="年龄类型"	
VAR6="项目名称1" VAR7="TG" VAR8="参考值1" VAR9="单位1"	VAR10="试验方法1"	
VAR11="项目名称2" VAR12="RLP" VAR13="参考值2"	 VAR14="单位	2" VAR15="试验方法2"	
VAR16="项目名称3"	VAR17="中间密度脂蛋白"	VAR18="参考值3"	VAR19="单位3"	VAR20="试验方法3"	
VAR21="项目名称4"	VAR22="高密度脂蛋白2"	VAR23="参考值4"	VAR24="单位4" VAR25="试验方法4"	
VAR26="项目名称5"	VAR27="LDL-C"	VAR28="参考值5"	VAR29="单位5"	VAR30="试验方法5"
VAR31="项目名称6"	VAR32="极低密度脂蛋白3"	VAR33="参考值6"	VAR34="单位6"	VAR35="试验方法6"	
VAR36="项目名称7"	VAR37="HDL-C"	VAR38="参考值7"	VAR39="单位7"	VAR40="试验方法7"
VAR41="项目名称8"	VAR42="TC"	VAR43="参考值8"	VAR44="单位8"	VAR45="试验方法8"
VAR46="项目名称9"	VAR47="LDL密度模式"	VAR48="参考值9"	VAR49="单位9"	VAR50="试验方法9"
VAR51="项目名称10"	VAR52="LDL-P"	VAR53="参考值10"	VAR54="单位10"	VAR55="试验方法10"
VAR56="项目名称11"	VAR57="高密度脂蛋白3"	VAR58="参考值11"	VAR59="单位11"	VAR60="试验方法11"
VAR61="项目名称12"	VAR62="低密度脂蛋白"	VAR63="参考值12"	VAR64="单位12"	VAR65="试验方法12"
VAR66="项目名称13"	VAR67="极低密度脂蛋白"	VAR68="参考值13"	VAR69="单位13"	VAR70="试验方法13"
VAR71="项目名称14"	VAR72="非高密度脂蛋白胆固醇"	VAR73="参考值14"	VAR74="单位14"	VAR75="试验方法14"
VAR76="项目名称15"	VAR77="脂蛋白 a(Lp(a))"	VAR78="参考值15"	VAR79="单位15"	VAR80="试验方法15"
VAR81="结果分析"	VAR82="风险评估"	VAR83="防治建议"	VAR84="备注";
RUN;

PROC FORMAT;
VALUE FSEX 1="男" 2="女";
run;

data vpa.nmiss;
set vpa.data;
if var3^=1 and var3^=2 then delete;
if var1=999999969999 then delete;
run;

data vpa.nmiss;
set vpa.nmiss;
format var3 FSEX.;
run;

/*资料视觉化*/
proc means data=vpa.nmiss mean median std min max;
var VAR7 VAR12 VAR17 VAR22 VAR27 VAR32 VAR37 VAR42 VAR52 VAR57 VAR62 VAR67 VAR72 VAR77;
run;

/*资料处理*/
data vpa.puredata;
set vpa.nmiss;
keep VAR3 VAR4 VAR7 VAR12 VAR17 VAR22 VAR27 VAR32 VAR37 VAR42 VAR47 VAR52 VAR57 VAR62 VAR67 VAR72 VAR77 VAR82;
RUN;
  /*风险评估为null*/
data vpa.TESTDATA;
set vpa.puredata;
if VAR82="NULL" or index(var82,"由于缺少")>0;
RUN;

data vpa.pudata;
set vpa.puredata;
if var82="NULL" or index(var82,"由于缺少")>0 then delete;
if index(var82,'低危')>0 then risk='A低危';
else if index(var82,'中危')>0 then risk="B中危";
else if index(var82,'极高危')>0 then risk='D极高危';
else risk="C高危";
run;

data aa;
set vpa.pudata;
keep risk;
proc print;
run;

/*相关*/
proc corr data=vpa.pudata;
var VAR7 VAR12 VAR17 VAR22 VAR27 VAR32 VAR37 VAR42 VAR52 VAR57 VAR62 VAR67 VAR72 VAR77;
run;

/*模式筛选*/
  /*全部数值*/
proc logistic data=vpa.pudata descending plots=(effect);
class VAR47(REF="A") VAR3;
model risk=VAR3 VAR4 VAR7 VAR12 VAR17 VAR22 VAR27 VAR32 VAR37 VAR42 VAR47 VAR52 VAR57 VAR62 VAR67 VAR72 VAR77;
RUN;

