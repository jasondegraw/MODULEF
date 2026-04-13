      SUBROUTINE SEM1D(BSEC,BS,BF,B,ITAB,NOEFF,NDCC,IND,IMPRE)
C ****************************************************
C *                                                  *
C * CE SOUS PROGRAMME EST APPELE PAR SEM
C ****************************************************
C
C ............................................................
C ...............................................................
C BUT:
C --
C    CALCUL DU SECOND MEMBRE DU SYSTEME FRONTALIER
C -----------------------------------------------------------------
C  LES PARAMETRES :
C  --------------
C      BSEC   : CONTIENS,EN SORTIE LE SECOND MEMBRE
C      BS     : SOMME SUR OMEGA GRAD(PSI)*GRAD(WI)
C      BF     :    -'-         OMEGA*WI
C      B      : EVENTUELLEMENT SOMME SUR GAMMA G2*WI
C      ITAB   : TABLEAU QUI CONTIENS LES NUMEROS DES NOEUDS FRONTIERE
C      NOEFF  : NOMBRE DE NOEUDS FRONTALIERS
C      NDCC   : NOMBRE DE CAS DE CHARGE
C      IND    : INDICATEUR D EXISTENCE DE L INTEGRALE SUR GAMMA
C               =1 PAS D INTEGRALE
C               =2 L INTEGRALE APPARAIT
C      IMPRE  : PARAMETRE D IMPRESSION
C ------------------------------------------------------------------
C PROGRAMMEUR:MARINA VIDRASCU         **** IRIA ****
C -1978-
C ------------------------------------------------------------------
C
       DOUBLE PRECISION BSEC,BS,BF,B
      DIMENSION BSEC(NDCC,*),BS(NDCC,*),BF(NDCC,*),
     +          B(NDCC,*),ITAB(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' SECOND MEMBRE DU SYSTEME FRONTIERE:'//(4(' B(',I3,
     +        ',',I5,')=',D15.7)))
C
      DO 1 I=1,NOEFF
           DO 2 N=1,NDCC
                BSEC(N,I)=BS(N,ITAB(I))-BF(N,ITAB(I))
                IF(IND.EQ.2) BSEC(N,I)=BSEC(N,I)-
     +                       B(N,ITAB(I))
    2      CONTINUE
    1 CONTINUE
      IF(IMPRE.GT.6) WRITE (IMPRIM,100) ((N,I,BSEC(N,I),I=1,NOEFF),N=1,
     +   NDCC)
      END
