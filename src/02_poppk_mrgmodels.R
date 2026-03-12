# values for Cli, Vc, Vp und Q from original publication
mrgcode_okada2018 <- "
$PARAM @annotated
Cli    : 4.25   : Population value for Clearance (L/h)
Vc     : 39.2  : Population value for Central Volume (L)
Vp     : 56.1  : Population value for Peripheral Volume (L)
Q      : 1.95   : Intercompartmental Clearance (L/h)

$CMT @annotated
CENT : Central compartment
PERI : Peripheral compartment

$MAIN
double k12 = Q / Vc;
double k21 = Q / Vp;
double k = Cli / Vc;

$ODE
dxdt_CENT = -k*CENT - k12*CENT + k21*PERI;
dxdt_PERI = k12*CENT - k21*PERI;

$TABLE
double CcE = CENT / Vc;
double Cc = CcE;

$CAPTURE
Cc Cli Vc Vp Q
"

# values for Cli, Vc, Vp und Q from original publication
mrgcode_goti2018 <- "
$PARAM @annotated
Cli    : 4.5   : Population value for Clearance (L/h)
Vc     : 58.4  : Population value for Central Volume (L)
Vp     : 38.4  : Population value for Peripheral Volume (L)
Q      : 6.5   : Intercompartmental Clearance (L/h)

$CMT @annotated
CENT : Central compartment
PERI : Peripheral compartment

$MAIN
double k12 = Q / Vc;
double k21 = Q / Vp;
double k = Cli / Vc;

$ODE
dxdt_CENT = -k*CENT - k12*CENT + k21*PERI;
dxdt_PERI = k12*CENT - k21*PERI;

$TABLE
double CcE = CENT / Vc;
double Cc = CcE;

$CAPTURE
Cc Cli Vc Vp Q
"

# values for Cli, Vc, Vp und Q from original publication
mrgcode_thomson2009 <- "
$PARAM @annotated
Cli   : 2.99   : Population value for Clearance (L/h)
Vc    : 53.3   : Population value for Central Volume (L)
Vp    : 57.8   : Population value for Peripheral Volume (L)
Q     : 2.28   : Intercompartmental Clearance (L/h)

$CMT @annotated
CENT : Central compartment
PERI : Peripheral compartment

$MAIN
double k12 = Q / Vc;
double k21 = Q / Vp;
double k = Cli / Vc;

$ODE
dxdt_CENT = -k*CENT - k12*CENT + k21*PERI;
dxdt_PERI = k12*CENT - k21*PERI;

$TABLE
double CcE = CENT / Vc;
double Cc = CcE;

$CAPTURE
Cc Cli Vc Vp Q
"

# values for Cli, Vc, Vp und Q from original publication
mrgcode_mangin2014 <- "
$PARAM @annotated
Cli : 1.55   : Population value for Clearance (L/h)
Vc : 27.2  : Population value for Central Volume (L)
Vp : 134  : Population value for Peripheral Volume (L)
Q   : 3.87   : Intercompartmental Clearance (L/h)

$CMT @annotated
CENT : Central compartment
PERI : Peripheral compartment

$MAIN
double k12 = Q / Vc;
double k21 = Q / Vp;
double k = Cli / Vc;

$ODE
dxdt_CENT = -k*CENT - k12*CENT + k21*PERI;
dxdt_PERI = k12*CENT - k21*PERI;

$TABLE
double CcE = CENT / Vc;
double Cc = CcE;

$CAPTURE
Cc Cli Vc Vp Q
"

# values for clearance and weight from the original publication
# Cli: Cli = 0.67 * 86.1 * 0.06 + 61.1^(-0.24) = 3.833912
# Vi: Vi = 0.82 * 2.49^1 * 73.0 = 149.0514
mrgcode_revilla2010 <- "
$PARAM @annotated
Cli : 3.833912   : Population value for Clearance (L/h)
Vi : 149.0514 : Population value for Central Volume (L)

$CMT @annotated
CENT : Central compartment

$MAIN
double k = Cli / Vi;

$ODE
// Two-compartment model ODEs
dxdt_CENT = -k*CENT;

$TABLE
double CcE = CENT / Vi;
double Cc = CcE;

$CAPTURE
Cc Cli Vi
"

# values for clearance and weight from the original publication
# Cli: Cli = 4.58 * (90.7 / 100) = 4.15406
# Vi: Vi = 1.53 * 74.8 = 114.444
mrgcode_roberts2011 <- "
$PARAM @annotated
Cli : 4.15406   : Population value for Clearance (L/h)
Vi : 114.444 : Population value for Central Volume (L)

$CMT @annotated
CENT : Central compartment

$MAIN
double k = Cli / Vi;

$ODE
dxdt_CENT = -k*CENT;

$TABLE
double CcE = CENT / Vi;
double Cc = CcE;

$CAPTURE
Cc Cli Vi
"

# values for clearance and weight from the original publication
# Cli: Cli = 6.54 * (125 / 125) = 6.54
# Vi: Vi = 0.51 * 148 = 75.48
mrgcode_adane2015 <- "
$PARAM @annotated
Cli : 6.54   : Population value for Clearance (L/h)
Vi : 75.48  : Population value for Central Volume (L)

$CMT @annotated
CENT : Central compartment

$MAIN
double k = Cli / Vi;

$ODE
dxdt_CENT = -k*CENT;

$TABLE
double CcE = CENT / Vi;
double Cc = CcE;

$CAPTURE
Cc Cli Vi
"

goti2018 <- mcode("mrgmodel_goti2018", mrgcode_goti2018)
thomson2009 <- mcode("mrgcode_thomson2009", mrgcode_thomson2009)
mangin2014 <- mcode("mrgcode_mangin2014", mrgcode_mangin2014)
okada2018 <- mcode("mrgcode_okada2018", mrgcode_okada2018)

revilla2010 <- mcode("mrgcode_revilla2010", mrgcode_revilla2010)
roberts2011 <- mcode("mrgcode_roberts2011", mrgcode_roberts2011)
adane2015 <- mcode("mrgcode_adane2015", mrgcode_adane2015)