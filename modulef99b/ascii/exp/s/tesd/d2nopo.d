' BENCMARK MODULEF NUMERO 2 : LEVIER'
!RP1=1
!RG1=2
!RP2=3
!RG2=4
!RP3=5
!RG3=6
 COUR
   2   $ IMPRE    NFONC REFMAXI=  8 NBARC1= 28 $
 COURBE1(X,Y)=(X -40.0000    )**2+(Y+0.000000    )**2
  -12.2500    ;
 COURBE2(X,Y)=(X -40.0000    )**2+(Y+0.000000    )**2
  -100.000    ;
 COURBE3(X,Y)=(X+0.000000    )**2+(Y+0.000000    )**2
  -56.2500    ;
 COURBE4(X,Y)=(X+0.000000    )**2+(Y+0.000000    )**2
  -240.250    ;
 COURBE5(X,Y)=(X+0.000000    )**2+(Y -70.0000    )**2
  -12.2500    ;
 COURBE6(X,Y)=(X+0.000000    )**2+(Y -70.0000    )**2
  -100.000    ;
 FIN
 POIN
   2 100      $ IMPRE  NPOINT $
 $ NOP NOREF(NOP)      X(NOP).       Y(NOP).  $
    1       RP2       7.50000      -0.227374E-12
    2       RP2      -7.50000      -0.244381E-05
    3       0       -6.00000        58.8645
    4       RG3      -7.71429        63.6368
    5       RG2      -9.09783        12.5491
    6        0      -6.00000        18.6212
    7       RG3       7.71429        63.6368
    8       0        6.00000        58.8645
    9       RG3       10.0000        70.0000
   10        0        6.00000        18.6212
   11       RG2        9.09783        12.5491
   12        0        12.5491        9.09783
   13        0        18.6212        6.00000
   14        0        28.8645        6.00000
   15        RG1       33.6368        7.71429
   16        RG1       33.6368       -7.71429
   17        0       28.8645       -6.00000
   18       RP3       3.50000        70.0000
   19        7       -3.50000        70.0000
   20       RP1       43.5000       0.000000
   21       RP1       36.5000      -0.114044E-05
   22        RG1       50.0000      -0.429153E-05
   23        0      18.6212       -6.00000
   24       RG2      -15.5000       0.953674E-06
   25        RG2       12.5491       -9.09783
   26       RG1       30.0000      -0.476837E-06
   27        RG2       15.5000      -0.190735E-05
   28       RG3      -10.0000        70.0000
   29       RG2       14.7438        4.78222
   30       RG2      14.7438       -4.78222
   31        RG1       30.9548       -4.26430
   32        RG1      30.9548        4.26429
   33        RG1      37.6462       -9.71903
   34        RG1      42.1285       -9.77085
   35        RG1      46.1831       -7.85933
   36        RG1      48.9953       -4.36858
   37        RP1      36.8466       -1.51859
   38        RP1      37.8178       -2.73641
   39        RP1      39.2212       -3.41225
   40        RP1      40.7788       -3.41225
   41        RP1      42.1822       -2.73641
   42        RP1      43.1534       -1.51859
   43        RP1      43.1534        1.51859
   44        RP1      42.1822        2.73641
   45        RP1      40.7788        3.41225
   46        RP1      39.2212        3.41225
   47        RP1      37.8178        2.73641
   48        RP1      36.8466        1.51859
   49        RG1      48.9953        4.36857
   50        RG1      46.1831        7.85933
   51        RG1      42.1285        9.77085
   52        RG1      37.6462        9.71903
   53       RG2      -14.5108       -5.44843
   54       RG2      -11.6696       -10.2015
   55       RG2      -7.33897       -13.6525
   56       RG2      -2.07163       -15.3609
   57       RG2       3.46012       -15.1089
   58       RG2       8.55025       -12.9284
   59       RP2      -7.04769       -2.56515
   60       RP2      -5.74533       -4.82091
   61       RP2      -3.75000       -6.49519
   62       RP2      -1.30236       -7.38606
   63       RP2       1.30236       -7.38606
   64       RP2       3.75000       -6.49519
   65       RP2       5.74533       -4.82091
   66       RP2       7.04769       -2.56515
   67       RP2       7.04769        2.56515
   68       RP2       5.74533        4.82091
   69       RP2       3.75000        6.49519
   70       RP2       1.30236        7.38606
   71       RP2      -1.30236        7.38606
   72       RP2      -3.75000        6.49519
   73       RP2      -5.74534        4.82090
   74       RP2      -7.04770        2.56515
   75       RG2       3.21746        15.1624
   76       RG2      -3.21746        15.1624
   77       RG2      -12.5335        9.11923
   78       RG2      -14.7397        4.79480
   79       RG3      -2.89490        60.4282
   80       RG3       2.89491        60.4282
   81        RG2      -9.41124        66.6194
   82        RG2       9.41124        66.6194
   83        RG2      -3.15339        68.4814
   84        RG2      -2.18221        67.2636
   85        RG2     -0.778824        66.5878
   86        RG2      0.778822        66.5878
   87        RG2       2.18221        67.2636
   88        RG2       3.15339        68.4814
   89        RG2       3.15339        71.5186
   90        RG2       2.18221        72.7364
   91        RG2      0.778823        73.4122
   92        RG2     -0.778824        73.4122
   93        RG2      -2.18221        72.7364
   94        RG2      -3.15339        71.5186
   95        RG2       9.00969        74.3388
   96        RG2       6.23490        77.8183
   97        RG2       2.22521        79.7493
   98        RG2      -2.22521        79.7493
   99        RG2      -6.23490        77.8183
  100        RG2      -9.00969        74.3388
 LIGN
   2  38     $ IMPRE   NDLM   $
 $NOLIGN  NOELIGN NEXTRG1  NEXTRG2  NOREFL  NFFRON      RAISON     $
     1       3      27      12       RG2     -1       1.00000
  29         $ NOEL       ARC $
     2       3      25      27       RG2     -1       1.00000
  30         $ NOEL       ARC $
     3       2      23      25       0       0       1.00000
     4       3      17      23       0      0       1.00000
     5       2      16      17       0       0       1.00000
     6       3      26      16      RG1     -1       1.00000
  31         $ NOEL       ARC $
     7       3      15      26      RG1     -1       1.00000
  32         $ NOEL       ARC $
     8       2      14      15       0       0       1.00000
     9       3      13      14       0      0       1.00000
    10       2      12      13       0      0       1.00000
    11       3      21      26       0      0       2.50000
    12       6      16      22       RG1     -1       1.00000
  33         $ NOEL       ARC $
  34         $ NOEL       ARC $
  35         $ NOEL       ARC $
  36         $ NOEL       ARC $
    13       3      20      22       0      0       2.50000
    14       8      21      20      RP1      -1       1.00000
  37         $ NOEL       ARC $
  38         $ NOEL       ARC $
  39         $ NOEL       ARC $
  40         $ NOEL       ARC $
  41         $ NOEL       ARC $
  42         $ NOEL       ARC $
    15       8      20      21      RP1     -1       1.00000
  43         $ NOEL       ARC $
  44         $ NOEL       ARC $
  45         $ NOEL       ARC $
  46         $ NOEL       ARC $
  47         $ NOEL       ARC $
  48         $ NOEL       ARC $
    16       6      22      15     RG1      -1       1.00000
  49         $ NOEL       ARC $
  50         $ NOEL       ARC $
  51         $ NOEL       ARC $
  52         $ NOEL       ARC $
    17       3      24       2       0      0      0.400000
    18       8      24      25      RG2     -1       1.00000
  53         $ NOEL       ARC $
  54         $ NOEL       ARC $
  55         $ NOEL       ARC $
  56         $ NOEL       ARC $
  57         $ NOEL       ARC $
  58         $ NOEL       ARC $
    19       3       1      27       0      0       2.50000
    20      10       2       1      RP2     -1       1.00000
  59         $ NOEL       ARC $
  60         $ NOEL       ARC $
  61         $ NOEL       ARC $
  62         $ NOEL       ARC $
  63         $ NOEL       ARC $
  64         $ NOEL       ARC $
  65         $ NOEL       ARC $
  66         $ NOEL       ARC $
    21      10       1       2      RP2     -1       1.00000
  67         $ NOEL       ARC $
  68         $ NOEL       ARC $
  69         $ NOEL       ARC $
  70         $ NOEL       ARC $
  71         $ NOEL       ARC $
  72         $ NOEL       ARC $
  73         $ NOEL       ARC $
  74         $ NOEL       ARC $
    22       2      12      11       0       0       1.00000
    23       4      11       5     RG2     -1       1.00000
  75         $ NOEL       ARC $
  76         $ NOEL       ARC $
    24       4       5      24      RG2     -1       1.00000
  77         $ NOEL       ARC $
  78         $ NOEL       ARC $
    25       2      10      11       0       0       1.00000
    26       8       8      10      0      0       1.00000
    27       2       7       8      0       0       1.00000
    28       4       4       7      RG3     -1       1.00000
  79         $ NOEL       ARC $
  80         $ NOEL       ARC $
    29       2       3       4      0       0       1.00000
    30       8       6       3      0      0       1.00000
    31       2       5       6       0      0       1.00000
    32       3      28      19       0      0      0.400000
    33       3      28       4      RG3     -1       1.00000
  81         $ NOEL       ARC $
    34       3       7       9      RG3     -1       1.00000
  82         $ NOEL       ARC $
    35       3      18       9       0      0       2.50000
    36       8      19      18      RP3     -1       1.00000
  83         $ NOEL       ARC $
  84         $ NOEL       ARC $
  85         $ NOEL       ARC $
  86         $ NOEL       ARC $
  87         $ NOEL       ARC $
  88         $ NOEL       ARC $
    37       8      18      19      RP3     -1       1.00000
  89         $ NOEL       ARC $
  90         $ NOEL       ARC $
  91         $ NOEL       ARC $
  92         $ NOEL       ARC $
  93         $ NOEL       ARC $
  94         $ NOEL       ARC $
    38       8       9      28      RG3     -1       1.00000
  95         $ NOEL       ARC $
  96         $ NOEL       ARC $
  97         $ NOEL       ARC $
  98         $ NOEL       ARC $
  99         $ NOEL       ARC $
 100         $ NOEL       ARC $
 QUAC
   2   1   1  10  -1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
   1                 $    NOLI    $
   2                 $    NOLI    $
   3                 $    NOLI    $
   4                 $    NOLI    $
   5                 $    NOLI    $
   6                 $    NOLI    $
   7                 $    NOLI    $
   8                 $    NOLI    $
   9                 $    NOLI    $
  10                 $    NOLI    $
   5   1    $    IMAX    NQUAD $
 QUAC
   2   2   1   5   1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  11                 $    NOLI    $
   6                 $    NOLI    $
  12                 $    NOLI    $
  13                 $    NOLI    $
  14                 $    NOLI    $
   3   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   1   2   3 0.000100   1   0   0
 TUER
   2   1
   1
 TUER
   2   1
   2
 QUAC
   2   1   1   5  -1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  11                 $    NOLI    $
  15                 $    NOLI    $
  13                 $    NOLI    $
  16                 $    NOLI    $
   7                 $    NOLI    $
   3   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   3   1   2 0.000100   1   0   0
 TUER
   2   1
   3
 TUER
   2   1
   1
 QUAC
   2   1   1   5  -1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  17                 $    NOLI    $
  18                 $    NOLI    $
   2                 $    NOLI    $
  19                 $    NOLI    $
  20                 $    NOLI    $
   3   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   2   1   3 0.000100   1   0   0
 TUER
   2   1
   2
 TUER
   2   1
   1
 QUAC
   2   1   1   7   1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  17                 $    NOLI    $
  21                 $    NOLI    $
  19                 $    NOLI    $
   1                 $    NOLI    $
  22                 $    NOLI    $
  23                 $    NOLI    $
  24                 $    NOLI    $
   3   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   3   1   2 0.000100   1   0   0
 TUER
   2   1
   3
 TUER
   2   1
   1
 QUAC
   2   1   1   8  -1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  23                 $    NOLI    $
  25                 $    NOLI    $
  26                 $    NOLI    $
  27                 $    NOLI    $
  28                 $    NOLI    $
  29                 $    NOLI    $
  30                 $    NOLI    $
  31                 $    NOLI    $
   4   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   2   1   3 0.000100   1   0   0
 TUER
   2   1
   2
 TUER
   2   1
   1
 QUAC
   2   1   1   6  -1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  32                 $    NOLI    $
  33                 $    NOLI    $
  28                 $    NOLI    $
  34                 $    NOLI    $
  35                 $    NOLI    $
  36                 $    NOLI    $
   3   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   3   1   2 0.000100   1   0   0
 TUER
   2   1
   3
 TUER
   2   1
   1
 QUAC
   2   1   1   4   1       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $
  32                 $    NOLI    $
  37                 $    NOLI    $
  35                 $    NOLI    $
  38                 $    NOLI    $
   3   1    $    IMAX    NQUAD $
$  IL FAUT CALCULER AUTOMATIQUEMENT LE EPS DU RECO
 RECO
   2   2   1   3 0.000100   1   0   0
 TUER
   2   1
   2
 TUER
   2   1
   1
 SAUV   $  ON SAUVE LA S.D. DE NIVEAU:  3   $
   2   3   0 T2NOPO
FIN
