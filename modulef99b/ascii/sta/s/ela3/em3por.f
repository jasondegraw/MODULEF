      SUBROUTINE EM3POR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,VOL,LVOL,
     + AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE
C  ---    SEGM 3POR
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C  ----------
C  VOL(1,2,3,4,5,6,7)  :  - VOL(2,3,4) PERMET DE DEFINIR LA
C  DIRECTION 'Y' LIEE AU REPERE NATUREL : LES 2 POINTS
C  EXTREMITES ET VOL(2:4) DEFINISSENT UN PLAN CONTENANT CETTE
C  DIRECTION . LA DIRECTION 'X' EST PORTEE PAR L AXE .
C  'Z' EST PERPENDICULAIRE AUX DEUX DIRECTIONS PRECEDENTES.
C                           - VOL(5) : INERTIE PRINCIPALE SUR 'Y'
C                           - VOL(6) : INERTIE PRINCIPALE SUR 'Z'
C                           - VOL(7) : SECTION
C                           - VOL(1) : MASSE VOLUMIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : C.COMPE INRIA AOUT 1986
C  ...................................................................
      INTEGER B1(6),B6(6),B3(6),B10(6),B2(3,3),B4(3,3),B5(3,3),
     + B7(3,3),B8(3,3),B9(3,3),A(3,3)
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION VOL(*),AE(*),ZI,YI,S,M,MI,AL,MC(3,3),
     +VAR1,VAR2,C2(6),S2(6),H2(6),HS(3,3),R(6),USAL,AL2,LAMBDA(3,3)
      COMMON/THELA0/I,INDICS,K,L,C2,S2,H2,HS,AL,AL2,LAMBDA,MC,NWW(926)
      DATA ( R(KK),KK=1,6 ) /0.3714285714285714D0,0.0523809523809524D0,
     +                       0.0095238095238095D0,0.1285714285714286D0,
     +                       0.0309523809523809D0,0.00714285714285714D0/
      DATA (  B1(KK),KK=1,6) / 1,2,3,4,5,6/
      DATA (  B6(KK),KK=1,6) / 28,35,36,43,44,45/
      DATA (  B3(KK),KK=1,6) / 10,14,15,19,20,21/
      DATA ( B10(KK),KK=1,6) / 55,65,66,76,77,78/
      DATA ((B2(I1,I2),I1=1,3),I2=1,3)/ 7,11,16,8,12,17,9,13,18/
      DATA ((B4(I1,I2),I1=1,3),I2=1,3)/ 22,29,37,23,30,38,24,31,39/
      DATA ((B5(I1,I2),I1=1,3),I2=1,3)/ 25,32,40,26,33,41,27,34,42/
      DATA ((B7(I1,I2),I1=1,3),I2=1,3)/ 46,56,67,47,57,68,48,58,69/
      DATA ((B8(I1,I2),I1=1,3),I2=1,3)/ 49,59,70,50,60,71,51,61,72/
      DATA ((B9(I1,I2),I1=1,3),I2=1,3)/ 52,62,73,53,63,74,54,64,75/
      DATA ((A(I1,I2),I1=1,3),I2=1,3)/1,2,4,2,3,5,4,5,6/
C
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 78*NBREMO
      NSTOC  = 1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LVOL  = 7*NBREMO
      RETURN
C
    2 IF(INDICS-1) 3,4,4
    3 CALL TH3POR(X,Y,Z,VOL(2),VOL(3),VOL(4))
      INDICS = 1
C
    4 YI  = VOL(5)
      ZI  = VOL(6)
      S   = VOL(7)
      M   = VOL(1)
      USAL  = S*M
      MI = YI + ZI
C
C BLOC 1 ET 6
      VAR1 = AL*USAL/3.D00
      VAR2 = AL*USAL*R(1)
      DO 11 I1=1,6
        AE(B1(I1)) = C2(I1)*VAR1 + S2(I1)*VAR2 + H2(I1)*VAR2
        AE(B6(I1)) = AE(B1(I1))
   11 CONTINUE
C BLOC 3 ET 10
       VAR1 = M*MI*AL/3.D00
       VAR2 = USAL*AL*AL2*R(3)
      DO 12 I1 =1,6
        AE(B3(I1))  = C2(I1)*VAR1 + (S2(I1) + H2(I1))*VAR2
        AE(B10(I1)) = AE(B3(I1))
   12 CONTINUE
C BLOC 4
       VAR1 = AL*USAL/6.D00
       VAR2 = USAL*AL*R(4)
       DO 13 I1=1,3
        DO 14 I2=1,3
        AE(B4(I1,I2))=C2(A(I1,I2))*VAR1+(S2(A(I1,I2))+H2(A(I1,I2)))*VAR2
   14  CONTINUE
   13 CONTINUE
C BLOC 8
        VAR1 = M*MI*AL/6.D00
        VAR2 = R(6)*USAL*AL*AL2
       DO 15 I1=1,3
        DO 16 I2=1,3
        AE(B8(I1,I2))=C2(A(I1,I2))*VAR1-(S2(A(I1,I2))+H2(A(I1,I2)))*VAR2
   16  CONTINUE
   15 CONTINUE
C BLOC 2 5 7 9
      VAR1 = USAL*AL2*R(2)
      VAR2 = USAL*AL2*R(5)
      DO 17 I1=1,3
        DO 18 I2=1,3
         AE(B2(I1,I2)) =  VAR1*MC(I1,I2)
         AE(B5(I1,I2)) = -VAR2*MC(I1,I2)
         AE(B7(I1,I2)) =  AE(B5(I1,I2))
         AE(B9(I1,I2)) = - AE(B2(I1,I2))
   18   CONTINUE
   17 CONTINUE
      END
