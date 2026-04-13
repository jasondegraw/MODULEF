      SUBROUTINE ECNQ2D(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +               X,Y,Z,VOL,LVOL,LTRAV,TRAV,NFPOBA,LCPT,
     +             NSIGMA,SIGMAE,DSIGMA,LVECT,INDICE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. EC3Q2D
C                      -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---   DE L ELEMENT HEXA3Q2D ELASTIQUE AUX NBPCC POINTS
C         DE CALCUL.
C   PARAMETRES D ENTREE :
C   ---------------------
C   M      : SUPER-TABLEAU
C   NOCAL  : 1 POUR LE PREMIER PASSAGE , 2 ENSUITE
C   NOTEL  : OPTION DE TRAITEMENT DE L ELEMENT > 0 ISOTROPE
C                                              < 0 ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DU TABLEAU
C   NTYTA  : TYPE DU TABLEAU (5:REEL DOUBLE PRECISION)
C   NINDI  : NOMBRE D INDICE
C   NSTOC  : CODE DE STOCKAGE
C   X,Y,Z  : COORDONNEES DES POINTS DE L ELEMENT
C   VOL    : MATRICE DE L ELASTICITE  DE L ELEMENT
C            CAS ISOTROPE   VOL(1) = MODULE YOUNG
C                           VOL(2) = COEFFICIENT DE POISSON
C            CAS ANISOTROPE LES 6 VALEURS
C   LVOL   : NOMBRE DE MOTS DU TABLEAU VOL
C   NFPOBA : NO FICHIER DIRECT DES TABLEAUX AUXILIAIRES A RECUPERER
C   LCPT   : POUR NOCAL = 2 NOMBRE D APPELS DE CE SOUS PROGRAMME
C
C   PARAMETRES RESULTATS :
C   ----------------------
C   NSIGMA : TABLEAU DESCRIPTIF DE SIGMAE ET DSIGMA  . TYPE ENTIER .
C   SIGMAE : COORDONNEES DES POINTS DE CALCUL        .      REEL   .
C   DSIGMA : LE TABLEAU DES CONTRAINTES              .      D.P.   .
C            A L APPEL CES 3 TABLEAUX SONT EN EQUIVALENCE AVEC SIGMAE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : D STEER 1990
C  .....................................................................
C ......................................................................
      DOUBLE PRECISION VOL(*),DSIGMA(LVECT,*),ELAS(6,6),VOL1(9)
      DIMENSION M(*),NSIGMA(LVECT,*),SIGMAE(LVECT,*),
     &          X(LVECT,*),Y(LVECT,*),Z(LVECT,*),NOTEL(LVECT,*)
     & ,TRAV(LTRAV)
      INTEGER IJT(20,3),INDICE(4,4)
      COMMON/PAQUET/IPAQUE
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA IA3Q25,IA3Q23/0,0/
      DATA IJT/ 1,4,7,10,13,16,19,22,25,28,31,34,37,40,43,46,49,52,
     &55,58,2,5,8,11,14,17,20,23,26,29,32,35,38,41,44,47,50,53,56,59,
     &3,6,9,12,15,18,21,24,27,30,33,36,39,42,45,48,51,54,57,60/
C
99999 FORMAT(' %% ERREUR ECNQ2D : LE CALCUL DES CONTRAINTES DE',
     +' L''ELEMENT ANISOTROPE  N  EXISTE PAS'/)
C
      IPAQUE = 1
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      N3Q25  = ICHAR4('3Q25')
      N3Q23  = ICHAR4('3Q23')
      NSTOC  = -1
      NMMAST = 38*LVECT+3240*NBREMO*LVECT
      IF(NOCAL.EQ.1) THEN
         NINDI  = 2
           IF (NOTEL(1,1) .GT. 0) THEN
         LTRAV  = 1674* LVECT*NBREMO  +82*LVECT
           LVOL  =  2*NBREMO
         ELSE IF(NOTEL(1,1) .EQ. -1. OR.NOTEL(1,1) .EQ .-21) THEN
         LTRAV  = 1674* LVECT*NBREMO  +82*LVECT
           LVOL  =  9*NBREMO
         ELSE
         LTRAV  = 2314* LVECT*NBREMO  +82*LVECT
           LVOL  = 21*NBREMO
         END IF
         LVOL   = 21*NBREMO
         RETURN
      ELSE
C
C
          IF ( LCPT .EQ. 1 ) THEN
            CALL FINDEL(M,NTYTA,N3Q23, IA3Q23, NFPOBA)
            CALL FINDEL(M,NTYTA,N3Q25, IA3Q25, NFPOBA)
         ELSE
            CALL FINDIA(N3Q25, IA3Q25 )
            IF (IA3Q25 .LE. 0) CALL FINDEL(M,NTYTA,N3Q25,IA3Q25,NFPOBA)
            CALL FINDIA(N3Q23, IA3Q23)
            IF (IA3Q23 .LE. 0) CALL FINDEL(M,NTYTA,N3Q23,IA3Q23,NFPOBA)
         END IF
C
         NNO   = M(IA3Q25+1)
         NPI   = M(IA3Q25+2)
         NPO   = 8 
         NPO1  = 20
         IAPOI = IA3Q25+6
         IAPOL = IAPOI + NBREMO*NPI
         IADPQ2 = IAPOL + NBREMO*NPO1*NPI
         IAPQ1 = IA3Q23+6+NBREMO*NPI
         IADPQ1= IAPQ1+NBREMO*NPO*NPI
      NBAR   =14
      NOPTIO = 0
      NBPCC  = 9
C  ----  LE PREMIER TABLEAU  ----
      DO  10 LV=1,LVECT
      NSIGMA(LV,1) = 1
      NSIGMA(LV,2) = 10
      NSIGMA(LV,3) = 10 + 3*NBPCC + 1
      NSIGMA(LV,4) = 2
      NSIGMA(LV,5) = 3
      NSIGMA(LV,6) = NBPCC
      NSIGMA(LV,7) = NTYTA
      NSIGMA(LV,8) = 6
      NSIGMA(LV,9) = 60
      NSIGMA(LV,10)= NOPTIO
10    CONTINUE
         IADF   = 1+NPI*LVECT*NBREMO
         IADFIN = IADF+9*LVECT*NBREMO
         IAA2   = IADFIN +9*LVECT*NBREMO
         IAXINT = IAA2   + LVECT*3*NNO*NPI *NBREMO
         IAYINT = IAXINT + NPI*LVECT
         IAZINT = IAYINT + NPI*LVECT
C DECALAGE POUR AVOIR ADRESSE PAIRE
         IAVOL1 =  IAZINT +(NPI+1)*LVECT
C
C   CALCUL DES TABLEAUX SIGMAE ET DSIGMA DE L ELEMENT
      IF (NOTEL(1,1) .GE. 0) THEN
C            CAS ISOTROPE
      CALL EC3C2Y(NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOI),M(IAPQ1),NBAR,
     +                  M(IADPQ2),M(IADPQ1),NOTEL,NDSDE,
     +                  LVOL/NBREMO,VOL,TRAV(IAVOL1),
     +                  SIGMAE(1,11),DSIGMA(1,38/NBREMO+1),LVECT,
     +                  TRAV(1),TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
     +                  TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2))
       ELSE IF (NOTEL(1,1) .EQ.-1 .OR .NOTEL(1,1) .EQ. -21) THEN
C           CAS ORTHOTROPE
C           --------------
      CALL EC3C2Y(NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOI),M(IAPQ1),NBAR,
     +                  M(IADPQ2),M(IADPQ1),NOTEL,NDSDE,
     +                  LVOL/NBREMO,VOL,VOL,
     +                  SIGMAE(1, 11),DSIGMA(1,38/NBREMO+1),LVECT,
     +                  TRAV(1),TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
     +                  TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2))
         ELSE
C           CAS ANISOTROPE
C           --------------
         WRITE (IMPRIM,99999)
         STOP
C            IAELAS=  IAZINT +(NPI+1)*LVECT
C            IAG   =  IAELAS +36*LVECT*NBREMO
C            IAG11 =  IAG    + 81*LVECT*NBREMO
C           IAG12 =  IAG11  + 9*LVECT*NBREMO
C            IAG13 =  IAG12  + 9*LVECT*NBREMO
C            IAG23 =  IAG13  + 9*LVECT*NBREMO
C            IAG22 =  IAG23  + 9*LVECT*NBREMO
C            IAG33 =  IAG22  + 9*LVECT*NBREMO
C            IAA1  =  IAG33  + 9*LVECT*NBREMO
C            IAAUX =  IAA1   + 400*LVECT*NBREMO
C            CALL EC3C2X(NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOI),M(IAPQ1),NBAR,
C     +               M(IVDPQ2),M(IADPQ1),NOTEL,NDSDE,VOL,
C     +               SIGMAE(1,11),DSIGMA(1,38/NBREMO+1),LVECT,
C     +               TRAV(1),TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
C     +               TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2),
C     +               TRAV(IAELAS),TRAV(IAG),TRAV(IAG11),TRAV(IAG12),
C     +               TRAV(IAG13),TRAV(IAG23),TRAV(IAG22),TRAV(IAG33),
C     +               TRAV(IAA1),TRAV(IAAUX))
         END IF
           INDICE(4,1) = LVECT
           INDICE(4,2) = 3259
           INDICE(4,4) = 2
      END IF
      END
