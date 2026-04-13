      SUBROUTINE TXYZ3D_A(IOPT,KAS)  
      IMPLICIT NONE
C ************************************************************
C MODIF DE TXYZ3D POUR QUE LES GRADUATIONS AIENT LA MEME TAILLE
C SUR LES DIFFERENTS AXES 
C LE PARAMETRE IOPT (QUI N'EXISTAIT PAS POUR TXYZ3D) PERMET
C D'AVOIR DES TAILLES DE PLUS EN PLUS GRANDES AU FUR ET 
C A MESURE QUE IOPT AUGMENTE ( DE 0 --> A 4 )
C
C KAS =1  ==> ON NE S'OCCUPE QUE DES AXES DE TYPE 1 OU 2 ( X ET Y )
C KAS #1  ==> ON CONSIDERE TOUS LES AXES
C
C CAS DE CONSTRUCTION AUTOMATIQUE DES AXES A AFFICHER
C C'EST A DIRE APPEL PREALABLE A    KNAXIN
C                                   DEFAXE
C                                   CONAX3
C PROGRAMMEUR : A. MARROCCO - INRIA - JUILLET 96
C
      INTEGER IOPT,KAS
C
      INTEGER NBAX,IP1,IP2,IEC,IREF,MODG,NGRAD,NSUB,NF,KL,KLEG,IPLA
      REAL VAL1,VAL2,XINT,XHX,XHY,XTIR,XEP,DIREC
      COMMON/ZAXYZ/NBAX,IP1(10),IP2(10),VAL1(10),VAL2(10),IEC(10),
     +IREF(10),MODG(10),NGRAD(10),NSUB(10),XINT(10),NF(10),XHX(10),
     +XHY(10),XTIR(10),XEP(10),KL(10),KLEG(10,15),IPLA(10),
     +DIREC(10,3)
C
      REAL XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX
      COMMON/BOITE/XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX
C
      REAL X1,X2,Y1,Y2,Z1,Z2
      COMMON/BOITET/X1,X2,Y1,Y2,Z1,Z2
C   
      REAL RDON
      INTEGER IDON
      COMMON/ZDEFAX/RDON(7),IDON(6)
C

      INTEGER IL,LEG,IPL
      COMMON/ZLEGEN/IL,LEG(15),IPL 
C
      INTEGER IS,IZ,ISIG,IPOS,IAXE
      COMMON/ZZDEFA/IS(2,6),IZ(6),ISIG(6),IPOS(6),IAXE(6)
C
      REAL P1(3),P2(3),XT(3)
      REAL XXFX,XXFY
      REAL  XLONGA(10) ,XLMIN,XLHARM,XLGEO,XLARITH,XLMAX,XLREF
      INTEGER K1,K2,NBI,I,JJ,K,IG,NBAX1,ITYP
      REAL V1,V2,XO,EC,VMI,VMA
      IF(NBAX.LE.0) RETURN 
      NBAX1 = MIN(6,NBAX) 
       XXFX = 1.
       XXFY = 1.
       XLHARM = 0.
       XLGEO  = 1.
       XLARITH= 0.
       XLMIN  = 1.E+30
       XLMAX  = -XLMIN
C
C CALCUL DE LONGUEUR DES AXES POUR POUVOIR NORMALISER LES ECRITURES 
C  ET TIRETS DE GRADUATIONS PAR RAPPORT A LONGUEUR DE REFERENCE
C  SI IOPT =<0  ==> LONGUEUR DE REFERENCE =  LE PLUS PETIT SEGMENT
C  SI IOPT = 1  ==> LONGUEUR DE REFERENCE =  MOYENNE HARMONIQUE
C  SI IOPT = 2  ==> LONGUEUR DE REFERENCE =  MOYENNE GEOMETRIQUE
C  SI IOPT = 3  ==> LONGUEUR DE REFERENCE =  MOYENNE ARITHMETIQUE
C  SI IOPT >=4  ==> LONGUEUR DE REFERENCE =  LE PLUS GRAND SEGMENT
      NBI = 0
      DO 91 I=1,NBAX1
      ITYP = IAXE(I)
      K1=IP1(I)
      V1=VAL1(I)
      IF( K1.EQ.1) THEN 
        P1(1)=X1
        P1(2)=Y1
        P1(3)=Z1
      ELSEIF(K1.EQ.2) THEN
        P1(1)=X2
        P1(2)=Y1
        P1(3)=Z1
      ELSEIF(K1.EQ.3) THEN
        P1(1)=X2
        P1(2)=Y2
        P1(3)=Z1
      ELSEIF(K1.EQ.4) THEN
        P1(1)=X1
        P1(2)=Y2
        P1(3)=Z1
      ELSEIF(K1.EQ.5) THEN
        P1(1)=X1
        P1(2)=Y1
        P1(3)=Z2
      ELSEIF(K1.EQ.6) THEN
        P1(1)=X2
        P1(2)=Y1
        P1(3)=Z2
      ELSEIF(K1.EQ.7) THEN
        P1(1)=X2
        P1(2)=Y2
        P1(3)=Z2
      ELSEIF(K1.EQ.8) THEN
        P1(1)=X1
        P1(2)=Y2
        P1(3)=Z2
      ENDIF
C
      V2=VAL2(I)
      K2=IP2(I)
      IF( K2.EQ.1) THEN 
        P2(1)=X1
        P2(2)=Y1
        P2(3)=Z1
      ELSEIF( K2.EQ.2) THEN 
        P2(1)=X2
        P2(2)=Y1
        P2(3)=Z1
      ELSEIF( K2.EQ.3) THEN 
        P2(1)=X2
        P2(2)=Y2
        P2(3)=Z1
      ELSEIF( K2.EQ.4) THEN 
        P2(1)=X1
        P2(2)=Y2
        P2(3)=Z1
      ELSEIF( K2.EQ.5) THEN 
        P2(1)=X1
        P2(2)=Y1
        P2(3)=Z2
      ELSEIF( K2.EQ.6) THEN 
        P2(1)=X2
        P2(2)=Y1
        P2(3)=Z2
      ELSEIF( K2.EQ.7) THEN 
        P2(1)=X2
        P2(2)=Y2
        P2(3)=Z2
      ELSEIF( K2.EQ.8) THEN 
        P2(1)=X1
        P2(2)=Y2
        P2(3)=Z2
      ENDIF
      XLONGA(I) = 0.
      DO JJ =1,3
        XLONGA(I) = XLONGA(I) + (P2(JJ) -P1(JJ) )**2
      ENDDO
      XLONGA(I) = SQRT(XLONGA(I))
      IF(KAS.NE.1 .OR. ITYP .NE.3)  THEN
        NBI = NBI +1
        IF(IOPT .LE. 0) THEN
           XLMIN = MIN(XLMIN,XLONGA(I))
        ELSEIF(IOPT.EQ.1) THEN 
           XLHARM = XLHARM + 1.0/XLONGA(I)
        ELSEIF(IOPT.EQ.2) THEN 
           XLGEO  = XLGEO * XLONGA(I)
        ELSEIF(IOPT.EQ.3) THEN 
           XLARITH = XLARITH + XLONGA(I)
        ELSEIF(IOPT.GE.4) THEN 
           XLMAX = MAX(XLMAX,XLONGA(I))
        ENDIF
      ENDIF
91      CONTINUE
C
C CHOIX DE LA LONGUEUR DE REFERENCE
        IF(IOPT .LE. 0) THEN
           XLREF   = XLMIN 
        ELSEIF(IOPT.EQ.1) THEN 
           XLHARM  = NBI/ XLHARM
           XLREF   = XLHARM 
        ELSEIF(IOPT.EQ.2) THEN 
           XLGEO   = XLGEO ** (1./NBI)
           XLREF   = XLGEO
        ELSEIF(IOPT.EQ.3) THEN 
           XLARITH = XLARITH/NBI
           XLREF   = XLARITH
        ELSEIF(IOPT.GE.4) THEN 
           XLREF   = XLMAX 
        ENDIF
      
C---------------------------------------------------------
CCCCCCCC
      DO 1 I=1,NBAX
      ITYP = IAXE(I)
      K1=IP1(I)
      V1=VAL1(I)
      GOTO (11,12,13,14,15,16,17,18),K1
   11 P1(1)=X1
      P1(2)=Y1
      P1(3)=Z1
      GOTO 20
   12 P1(1)=X2
      P1(2)=Y1
      P1(3)=Z1
      GOTO 20
   13 P1(1)=X2
      P1(2)=Y2
      P1(3)=Z1
      GOTO 20
   14 P1(1)=X1
      P1(2)=Y2
      P1(3)=Z1
      GOTO 20
   15 P1(1)=X1
      P1(2)=Y1
      P1(3)=Z2
      GOTO 20
   16 P1(1)=X2
      P1(2)=Y1
      P1(3)=Z2
      GOTO 20
   17 P1(1)=X2
      P1(2)=Y2
      P1(3)=Z2
      GOTO 20
   18 P1(1)=X1
      P1(2)=Y2
      P1(3)=Z2
   20 CONTINUE
C
      V2=VAL2(I)
      K2=IP2(I)
      GOTO (21,22,23,24,25,26,27,28),K2
   21 P2(1)=X1
      P2(2)=Y1
      P2(3)=Z1
      GOTO 30
   22 P2(1)=X2
      P2(2)=Y1
      P2(3)=Z1
      GOTO 30
   23 P2(1)=X2
      P2(2)=Y2
      P2(3)=Z1
      GOTO 30
   24 P2(1)=X1
      P2(2)=Y2
      P2(3)=Z1
      GOTO 30
   25 P2(1)=X1
      P2(2)=Y1
      P2(3)=Z2
      GOTO 30
   26 P2(1)=X2
      P2(2)=Y1
      P2(3)=Z2
      GOTO 30
   27 P2(1)=X2
      P2(2)=Y2
      P2(3)=Z2
      GOTO 30
   28 P2(1)=X1
      P2(2)=Y2
      P2(3)=Z2
   30 CONTINUE      
      XXFY =1.
      XXFX =1.
      IF(KAS.NE.1 .OR. ITYP .NE.3) THEN
        XXFY = XLREF/XLONGA(I)
        XXFX = XXFY
      ENDIF
    
C ON POURRAIT LIMITER LE COEFF DE DEFORMATION  DANS LES 2 SENS
C      XXFY = MAX(0.2, MIN(XXFY,5.))
       XXFX = MAX(0.5, MIN(XXFX,1.25))
C
      DO 100 K=1,3
  100 XT(K)=DIREC(I,K)
      IDON(1)=IEC(I)
      IDON(2)=IREF(I)
      IDON(3)=MODG(I)
      IDON(4)=NGRAD(I)
      IDON(5)=NSUB(I)
      IDON(6)=NF(I)
      RDON(3)=XTIR(I) * XXFY
      RDON(4)=XHX(I)  * XXFX
      RDON(5)=XHY(I)  * XXFY
      RDON(6)=XEP(I)
      RDON(7)=XINT(I)
      IL=KL(I)
      DO 101 K=1,15
  101 LEG(K)=KLEG(I,K)
      IPL=IPLA(I)
      CALL TAX3D(P1,P2,V1,V2,XT,XO,EC,IG,VMI,VMA)
    1 CONTINUE
      END
