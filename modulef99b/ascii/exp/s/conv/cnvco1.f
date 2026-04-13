      SUBROUTINE CNVCO1(M,IOPT,NOMBIB,NDIM,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  AIDE POUR CNVCOM (COMAXX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*4 OUINON,NOMBIB
      LOGICAL ITEST,ISORT
C
      IRET = 0
      IF ( IOPT .EQ. 1 ) THEN
         WRITE (IMPRIM,100)
      ELSE IF ( IOPT .EQ. 2  .OR.  IOPT .EQ. 3 ) THEN
         WRITE (IMPRIM,110)
         IF ( NOMBIB .EQ. 'THER' ) THEN
    1       CONTINUE
            WRITE (IMPRIM,500)
            CALL LIBMAJ(OUINON)
            IF ( OUINON(1:1) .EQ. '2') WRITE (IMPRIM,120)
            IF ( OUINON(1:1) .EQ. '3') WRITE (IMPRIM,140)
            IF ( OUINON(1:1) .EQ. 'A') WRITE (IMPRIM,150)
            IF ( OUINON(1:1) .EQ. 'H') WRITE (IMPRIM,130)
            IF ( OUINON(1:1) .EQ. 'I') WRITE (IMPRIM,200)
            IF ( OUINON(1:1) .EQ. 'F' .OR. OUINON(1:1) .EQ. 'E' ) RETURN
            GO TO 1
         ELSE IF ( NOMBIB .EQ. 'ELAS' ) THEN
    2       CONTINUE
            WRITE (IMPRIM,510)
            CALL LIBMAJ(OUINON)
            IF ( OUINON(1:1) .EQ. '2') WRITE (IMPRIM,120)
            IF ( OUINON(1:1) .EQ. '3') WRITE (IMPRIM,140)
            IF ( OUINON(1:1) .EQ. 'A') WRITE (IMPRIM,150)
            IF ( OUINON(1:1) .EQ. 'H') WRITE (IMPRIM,130)
            IF ( OUINON(1:1) .EQ. 'S') WRITE (IMPRIM,119)
            IF ( OUINON(1:1) .EQ. 'P') WRITE (IMPRIM,160)
            IF ( OUINON(1:1) .EQ. 'C') WRITE (IMPRIM,170)
            IF ( OUINON(1:1) .EQ. 'F' .OR. OUINON(1:1) .EQ. 'E' ) RETURN
            GO TO 2
         ELSE IF ( NOMBIB .EQ. 'ELNL' ) THEN
            WRITE (IMPRIM,190)
         ELSE
            WRITE (IMPRIM,520) NOMBIB
            IRET = 1
         END IF
      END IF
C
C 100 FORMAT(/' ******  LIBRARY NAME  ******'/                          #GB
C    +' -- THER  : THERMAL'/                                            #GB
C    +' -- ELAS  : LINEAR ELASTICITY ( SMALL DEFORMATIONS )'/           #GB
C    +' -- ELNL  : NON-LINEAR ELASTICITY ')                             #GB
C 110 FORMAT(/,' ******  FINITE ELEMENT NAMES  ******'/                 #GB
C    +' ** IT IS COMPOSED OF 2 WORDS OF 4 CHARACTERS EACH :'/           #GB
C    +'       WORD 1 : GEOMETRY OF THE ELEMENT .'/                      #GB
C    +'       WORD 2 : INTERPOLATION .'/                                #GB
C    +'     EXAMPLE : TRIA 2P1D  FOR A LAGRANGE TRIANGLE OF DEGREE 1'/  #GB
C    +'               ---- ----')                                       #GB
C 119 FORMAT(' SEGM 2BAR  : 2D BAR  , 2 DISPLACEMENTS'/                 #GB
C    +       ' SEGM 3BAR  : 3D BAR  , 3 DISPLACEMENTS'/                 #GB
C    +       ' SEGM 2POR  : 2D BEAM , 2 DISPLAC. 1 ROTAT.'/             #GB
C    +       ' SEGM 3POR  : 3D BEAM , 3 DISPLAC. 3 ROTAT.')             #GB
C 120 FORMAT(' TRIA 2P1D  : LAGRANGE TRIANGLE    DEGREE 1'/             #GB
C    +       ' QUAD 2Q1D  : LAGRANGE QUADRANGLE  DEGREE 1'/             #GB
C    +       ' TRIA 2P2D  : LAGRANGE TRIANGLE    DEGREE 2'/             #GB
C    +       ' TRIA 2P2C  : LAGRANGE TRIANGLE    DEGREE 2  ISO'/        #GB
C    +       ' QUAD 2Q2C  : LAGRANGE QUADRANGE   DEGREE 2  ISO'/        #GB
C    +       ' TRIA 2P3D  : HERMITIAN TRIANGLE     DEGREE 3')           #GB
C 130 FORMAT(' TRIA HT10  : PRIMAL HYBRID TRIANGLE DEGREE 1'/           #GB
C    +       ' TRIA MT10  : MIXED TRIANGLE         DEGREE 1 , 0'/       #GB
C    +       ' QUAD MQ10  : MIXED QUADRANGLE       DEGREE 1 , 0'/       #GB
C    +       ' TRIA MT21  : MIXED TRIANGLE         DEGREE 2 , 1'/       #GB
C    +       ' QUAD MQ21  : MIXED QUADRANGLE       DEGREE 2 , 1'/       #GB
C    +       ' TRI2 THD2  : DUAL HYBRID TRIANGLE   DEGREE 2'/           #GB
C    +       ' TRI2 TEQ2  : EQUILIBRIUM TRIANGLE   DEGREE 2'/           #GB
C    +       ' QUAD WACH  : WACHPRESS QUADRANGLE '/                     #GB
C    +       ' TRIA 2DCD  : UPWIND TRANSPORT TRIANGLE DEGRE 1')         #GB
C 140 FORMAT(' TETR 3P1D  : LAGRANGE TETRAHEDRON DEGREE 1'/             #GB
C    +       ' TETR M3T1  : MIXED TETRAHEDRON    DEGREE 1'/             #GB
C    +       ' PENT 3R1D  : LAGRANGE PENTAHEDRON DEGREE 1'/             #GB
C    +       ' HEXA 3Q1D  : LAGRANGE HEXAHEDRON  DEGREE 1'/             #GB
C    +       ' HEXA 3Q2D  : LAGRANGE HEXAHEDRON  DEGREE 2'/             #GB
C    +       ' HEXA 3Q2C  : LAGRANGE HEXAHEDRON  DEGREE 2  ISO'/        #GB
C    +       ' HEXA M3H1  : MIXED HEXAHEDRON     DEGREE 1')             #GB
C 150 FORMAT(' TRIA AP1D  : LAGRANGE TRIANGLE   DEGRE 1 '/              #GB
C    +       ' QUAD AQ1C  : LAGRANGE QUADRANGLE DEGREE 1 '/             #GB
C    +       ' TRIA AP2C  : LAGRANGE TRIANGLE   DEGREE 2 '/             #GB
C    +       ' QUAD AQ2C  : LAGRANGE QUADRANGLE DEGREE 2 ')             #GB
C 160 FORMAT(' TRIA 2F3D  : PLATE TRIANGLE   DEGREE 3'/                 #GB
C    +       ' MIXT HHJ1  : PLATE TRIANGLE   DEGREE 1  MIXED'/          #GB
C    +       ' TRIA CLOT  : PLATE TRIANGLE   DEGREE 3  CLOUGH TOCHER'/  #GB
C    +       ' TRIA CLTR  : PLATE TRIANGLE   DEGREE 3   '' REDUCED'/    #GB
C    +       ' HYBR H31D  : PLATE TRIANGLE   DEGREE 3  PIAN BREZZI'/    #GB
C    +       ' TRIA ARGP  : PLATE TRIANGLE   DEGREE 5  ARGYRIS'/        #GB
C    +       ' TRIA HERR  : PLATE TRIANGLE   DEGREE 3'' HERMITIAN'/     #GB
C    +       ' TRIA 2HRD  : HYBRID PLATE TRIANGLE '/                    #GB
C    +       ' TRIA DKTP  : BATOZ PLATE TRIANGLE ')                     #GB
C 170 FORMAT(' SEGM HLCR  : P1 LAGRANGE P3 HERMITIAN SHELL SEGMENT'/    #GB
C    +       ' TRIA CPH1  : SHELL TRIANGLE  DEGREE 1'/                  #GB
C    +       ' TRIA ARGC  : SHELL TRIANGLE  DEGREE 3 ARGYRIS'/          #GB
C    +       ' TRIA ARGA  : SHELL TRIANGLE  ARGYRIS GANEV'/             #GB
C    +       ' TRIA CQFA  : P1 + DKT SHELL TRIANGLE  '/                 #GB
C    +       ' SEGM ACQH  : P1-P3 AXISYMMET. SHELL SEGMENT')            #GB
C 180 FORMAT(' TRIA HP12  : PRIMAL HYBRID TRIANGLE  DEGREE 2 , 1'/      #GB
C    +       ' TRIA HP16  : PRIMAL HYBRID TRIANGLE  16 DL'/             #GB
C    +       ' TETR HP45  : PRIMAL HYBRID TETRAHEDRON 45 DL')           #GB
C 190 FORMAT(' QUAD AQ1D  : LAGRANGE QUADRANGLE  DEGERE 1 AXI '/        #GB
C    +       ' TRIA A7NO  : RUAS TRIANGLE 7 NODES AXI'/                 #GB
C    +       ' TRIA 7NOE  : RUAS TRIANGLE 7 NODES PLAN'/                #GB
C    +       ' HEXA 3Q1D  : LAGRANGE HEXAHEDRON  DEGREE 1  ')           #GB
C 200 FORMAT(' THERMAL COUPLING BETWEEN TWO SUB-DOMAINS IN NON-PERFECT  #GB
C    +         CONTACT :'/                                              #GB
C    +       ' QUAD 2I1D  : LAGRANGE QUADRANGLE DEGREE 1'/              #GB
C    +       ' QUAD 2A1D  : LAGRANGE QUADRANGLE DEGREE 1 AXI'/ )        #GB
C 500 FORMAT(' -- 2D - 3D - HYBRID - AXI - INTERFACE - END?'/           #GB
C    +       '    -    -    -         -     -   ')                      #GB
C 510 FORMAT(' -- 2D - 3D - HYBRIB - AXI - SEGMENT - PLATE - SHELL ',   #GB
C    +       '- END ?'/                                                 #GB
C    +       '    -    -    -         -     -         -        -     ', #GB
C    +       '  -    ')                                                 #GB
C 520 FORMAT(' ** WARNING CNVCO1 : LIBRARY ',A4,' NOT DEFINED')         #GB
C
  100 FORMAT(/' ******  NOM DES BIBLIOTHEQUES  ******'/                 #F
     +' -- THER  : THERMIQUE'/                                          #F
     +' -- ELAS  : ELASTICITE LINEAIRE ( PETITES DEFORMATIONS )'/       #F
     +' -- ELNL  : ELASTICITE NON LINEAIRE ')                           #F
  110 FORMAT(/,' ******  NOM DES ELEMENTS FINIS  ******'/               #F
     +' ** IL EST COMPOSE DE 2 MOTS DE 4 CARACTERES CHACUNS :'/         #F
     +'       MOT 1 : GEOMETRIE DE L''ELEMENT .'/                       #F
     +'       MOT 2 : INTERPOLATION .'/                                 #F
     +'     EXEMPLE : TRIA 2P1D  POUR TRIANGLE  LAGRANGE DE DEGRE 1'/   #F
     +'               ---- ----')                                       #F
  119 FORMAT(' SEGM 2BAR  : BARRE  2D , 2 DEPLACEMENTS'/                #F
     +       ' SEGM 3BAR  : BARRE  3D , 3 DEPLACEMENTS'/                #F
     +       ' SEGM 2POR  : POUTRE 2D , 2 DEPLAC. 1 ROTAT.'/            #F
     +       ' SEGM 3POR  : POUTRE 3D , 3 DEPLAC. 3 ROTAT.')            #F
  120 FORMAT(' TRIA 2P1D  : TRIANGLE   LAGRANGE  DEGRE 1'/              #F
     +       ' QUAD 2Q1D  : QUADRANGLE LAGRANGE  DEGRE 1'/              #F
     +       ' TRIA 2P2D  : TRIANGLE   LAGRANGE  DEGRE 2'/              #F
     +       ' TRIA 2P2C  : TRIANGLE   LAGRANGE  DEGRE 2  ISO'/         #F
     +       ' QUAD 2Q2C  : QUADRANGLE LAGRANGE  DEGRE 2  ISO'/         #F
     +       ' TRIA 2P3D  : TRIANGLE   HERMITE   DEGRE 3')              #F
  130 FORMAT(' TRIA HT10  : TRIANGLE   HYBRIDE PRIMALE  DEGRE 1'/       #F
     +       ' TRIA MT10  : TRIANGLE   MIXTE  DEGRE 1 , 0'/             #F
     +       ' QUAD MQ10  : QUADRANGLE MIXTE  DEGRE 1 , 0'/             #F
     +       ' TRIA MT21  : TRIANGLE   MIXTE  DEGRE 2 , 1'/             #F
     +       ' QUAD MQ21  : QUADRANGLE MIXTE  DEGRE 2 , 1'/             #F
     +       ' TRI2 THD2  : TRIANGLE   HYBRIDE DUAL  DEGRE 2'/          #F
     +       ' TRI2 TEQ2  : TRIANGLE   EQUILIBRE  DEGRE 2'/             #F
     +       ' QUAD WACH  : QUADRANGLE WACHPRESS'/                      #F
     +       ' TRIA 2DCD  : TRIANGLE   TRANSPORT DECENTRE  DEGRE 1')    #F
  140 FORMAT(' TETR 3P1D  : TETRAEDRE LAGRANGE  DEGRE 1'/               #F
     +       ' TETR M3T1  : TETRAEDRE MIXTE     DEGRE 1'/               #F
     +       ' PENT 3R1D  : PENTAEDRE LAGRANGE  DEGRE 1'/               #F
     +       ' HEXA 3Q1D  : HEXAEDRE  LAGRANGE  DEGRE 1'/               #F
     +       ' HEXA 3Q2D  : HEXAEDRE  LAGRANGE  DEGRE 2'/               #F
     +       ' HEXA 3Q2C  : HEXAEDRE  LAGRANGE  DEGRE 2  ISO'/          #F
     +       ' HEXA M3H1  : HEXAEDRE  MIXTE     DEGRE 1')               #F
  150 FORMAT(' TRIA AP1D  : TRIANGLE   LAGRANGE  DEGRE 1 '/             #F
     +       ' QUAD AQ1C  : QUADRANGLE LAGRANGE  DEGRE 1 '/             #F
     +       ' TRIA AP2C  : TRIANGLE   LAGRANGE  DEGRE 2 '/             #F
     +       ' QUAD AQ2C  : QUADRANGLE LAGRANGE  DEGRE 2 ')             #F
  160 FORMAT(' TRIA 2F3D  : TRIANGLE   PLAQUE  DEGRE 3'/                #F
     +       ' MIXT HHJ1  : TRIANGLE   PLAQUE  DEGRE 1  MIXTE'/         #F
     +       ' TRIA CLOT  : TRIANGLE   PLAQUE  DEGRE 3  CLOUGH TOCHER'/ #F
     +       ' TRIA CLTR  : TRIANGLE   PLAQUE  DEGRE 3   ''   REDUIT'/  #F
     +       ' HYBR H31D  : TRIANGLE   PLAQUE  DEGRE 3  PIAN BREZZI'/   #F
     +       ' TRIA ARGP  : TRIANGLE   PLAQUE  DEGRE 5  ARGYRIS'/       #F
     +       ' TRIA HERR  : TRIANGLE   PLAQUE  DEGRE 3'' HERMITE'/      #F
     +       ' TRIA 2HRD  : TRIANGLE   PLAQUE  HYBRIDE'/                #F
     +       ' TRIA DKTP  : TRIANGLE   PLAQUE  BATOZ')                  #F
  170 FORMAT(' SEGM HLCR  : SEGMENT    COQUE P1 LAGRANGE P3 HERMITE'/   #F
     +       ' TRIA CPH1  : TRIANGLE   COQUE  DEGRE 1'/                 #F
     +       ' TRIA ARGC  : TRIANGLE   COQUE  DEGRE 3 ARGYRIS'/         #F
     +       ' TRIA ARGA  : TRIANGLE   COQUE  ARGYRIS GANEV'/           #F
     +       ' TRIA CQFA  : TRIANGLE   COQUE  P1 + DKT'/                #F
     +       ' SEGM ACQH  : SEGMENT    COQUE AXISYMET. P1-P3')          #F
  180 FORMAT(' TRIA HP12  : TRIANGLE   HYBRIDE PRIMALE  DEGRE 2 , 1'/   #F
     +       ' TRIA HP16  : TRIANGLE   HYBRIDE PRIMALE  16 DL'/         #F
     +       ' TETR HP45  : TETRAEDRE  HYBRIDE PRIMALE  45 DL')         #F
  190 FORMAT(' QUAD AQ1D  : QUADRANGLE LAGRANGE  DEGRE 1 AXI '/         #F
     +       ' TRIA A7NO  : TRIANGLE   RUAS  7 NOEUDS AXI'/             #F
     +       ' TRIA 7NOE  : TRIANGLE   RUAS  7 NOEUDS PLAN'/            #F
     +       ' HEXA 3Q1D  : HEXAEDRE   LAGRANGE  DEGRE 1  ')            #F
  200 FORMAT(' COUPLAGE THERMIQUE ENTRE DEUX SOUS DOMAINE EN CONTACT    #F
     +         NON PARFAIT :'/                                          #F
     +       ' QUAD 2I1D  : QUADRANGLE LAGRANGE DEGRE 1'/               #F
     +       ' QUAD 2A1D  : QUADRANGLE LAGRANGE DEGRE 1 AXI'/ )         #F
  500 FORMAT(' -- 2D - 3D - HYBRIDE - AXI - INTERFACE - FIN?'/          #F
     +       '    -    -    -         -     -   ')                      #F
  510 FORMAT(' -- 2D - 3D - HYBRIDE - AXI - SEGMENT - PLAQUE - COQUE ', #F
     +       '- FIN ?'/                                                 #F
     +       '    -    -    -         -     -         -        -     ', #F
     +       '  -    ')                                                 #F
  520 FORMAT(' ** WARNING CNVCO1 : BIBLIOTHEQUE ',A4,' NON DEFINIE')    #F
C
      END
