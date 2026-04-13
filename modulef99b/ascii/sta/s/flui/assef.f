      SUBROUTINE ASSEF (FX,FY,ITM,ISM,LM,LL,NU,S,SM,IF,NM,NT,MT,IRA,F)
C **********************************************************************
C
C  BUT : CALCULER LA CONTRIBUTION DES FORCES EXTERIEURES AU SECOND
C  ----- MEMBRE POUR LE MODULE NSNCST .
C
C  PE :
C  ----
C  FX,FY : TAB. DE DIM. NM DESTINES A CONTENIR LES FORCES AU MILIEU
C          DES ARETES .
C  ITM,ISM,LM,LL,NU,S,SM,IF,NM,NT,MT,IRA : CF. SP NSNCST,NSNCS0
C  PS :
C  ----
C  F : TAB. DE DIM. MT=NB D'INCONNUES CONTENANT LA CONTRIBUTION DES
C      FORCES EXTERIEURES AU SECOND MEMBRE .
C
C  PROGRAMMEUR : PH. CAUSSIGNAC , EPFL , FEVRIER 1983 .
C  -------------
C
C **********************************************************************
      DOUBLE PRECISION BE
      DIMENSION FX(*),FY(*),ITM(*),ISM(*),LM(*),LL(*),NU(*),S(*),SM(*),
     +          IF(*),IRA(*),F(*),NUT(6),FE(2,3),BE(6)
      COMMON /COMTEM/ TEMPS,NIT
C
C     INITIALISER F A ZERO ET LES VAL. FX,FY DE LA FORCE .
C
      DO 1 I=1,MT
         F(I) = 0.0
    1 CONTINUE
C
      CALL INIFOR (FX,FY,ITM,ISM,LM,LL,NU,S,SM,IF,NM,TEMPS)
C
C     BOUCLE SUR LES ELEMENTS
C
      DO 100 IT=1,NT
         CALL CALAUX (S,NU,LL,ITM,NUT,IT)
C
C        METTRE DS FE LA VALEUR DES FORCES AU MILIEU DES ARETES
C
         DO 10 I=1,3
            J = NUT(I+3)
            IN = IABS(LL(J))
            FE(1,I) = FX(IN)
            FE(2,I) = FY(IN)
   10    CONTINUE
C
C     CALCULER LA CONTRIBUTION AU SEC. MEMBRE
C
      CALL CALF (FE,BE)
C
C     ASSEMBLAGE
C
         DO 20 I=1,6
            J = NUT(I)
            IEQ = IRA(J)
            IF (IEQ.LE.0)  GOTO  20
            F(IEQ) = F(IEQ) + BE(I)
   20    CONTINUE
  100 CONTINUE
C
      END
