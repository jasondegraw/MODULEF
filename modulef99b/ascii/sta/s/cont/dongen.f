      SUBROUTINE DONGEN (BDC3,NREF,NOP,NELR,NPARAM,COOR,NUMREF,NISO,
     .                   NNCV,NBNZA,ITRAV,TRAV)
C
C=======================================================================
C     BUT : PROBLEMES DE CONTACT : CONSTRUCTION DES TABLEAUX DECRIVANT
C           LES NOEUDS DE CONTACT.
C
C     ARGUMENTS DE SORTIE :
C     ---------------------
C     NNCV   (2,NBNC) , TABLEAU ENTIER TEL QUE POUR LE I-IEME NOEUD DE
C                       CONTACT :
C                       NNCV(1,I) : NUMERO DE CE NOEUD,
C                       NNCV(2,I) : NUMERO DE REFERENCE DE LA ZONE A
C                                   LAQUELLE IL APPARTIENT,
C     NBNZA (2,NBZC)  , TABLEAU ENTIER TEL QUE, POUR LA I-IEME ZONE DE
C                       CONTACT :
C                       NBNZA(1,I) : NOMBRE DE NOEUDS DE CETTE ZONE,
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          MANQUE,MIXBLR
      INTEGER          DEB,FIN,BDC3(3,*),ITRAV(*),NBNZA(2,NBZC),
     .                 NISO(2,*),NELR(*),NNCV(2,*),NOP(3,NE),
     .                 NPARAM(3,NE),NREF(NOE),NUMREF(NBZC),ZONE
      REAL             TRAV(*)
      DOUBLE PRECISION COOR(2,*)
      COMMON /CTFPAR/  CTFPA1,NOE,NE,NB,CTFPA2,NBZC,CTFPA3,NBNC,
     .                 CTFPA4(7)
      COMMON /CTFLOG/  CTFLO1(6),MIXBLR,CTFLO2(8)
      COMMON /CTFINT/  CTFIN1(3),NBNDZ,MANQUE,NBNDNR,CTFIN2(5)
C
C - - NOEUDS DE CONTACT EVENTUELLEMENT NON REFERENCES POUR CELA
C
      IF (MANQUE)  CALL CISOLE (NUMREF,NOP,NELR,NPARAM,NISO)
C
C - - TABLEAU NNCV (DIM PROVISOIRE : 2*NOE, RAMENEE ENSUITE A 2*NBNC)
C - - RECUPERATION DES NOEUDS TRAITES EN REPERE (N,T) DECRITS PAR
C - - ZONES REFERENCEES DANS NUMREF
C
      NBNC = 0
      DO 3 ZONE=1,NBZC
      NREFZ = NUMREF(ZONE)
      NBNDZ = 0
      DO 1 ND=1,NOE
      IF (NREF(ND).EQ.NREFZ)  THEN
         NBNDZ = NBNDZ+1
         NBNC  = NBNC +1
         NNCV(1,NBNC) = ND
         NNCV(2,NBNC) = NREFZ
      END IF
    1 CONTINUE
      IF (MANQUE)  THEN
         DO 2 I=1,NBNDNR
         NOREF = NISO(2,I)
         IF (NOREF.EQ.NREFZ)  THEN
            NBNDZ = NBNDZ+1
            NBNC  = NBNC +1
            NNCV(1,NBNC) = NISO(1,I)
            NNCV(2,NBNC) = NREFZ
         END IF
    2    CONTINUE
      END IF
*
      NBNZA(1,ZONE) = NBNDZ
    3 NBNZA(2,ZONE) = 0
C
C - - CLASSEMENT DES NOEUDS A L'INTERIEUR DES ZONES DANS LE TABLEAU NNCV
C
      FIN = 0
      DO 6 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB = FIN+1
      FIN = FIN+NBNDZ
      IF (NBNDZ.GT.1)  THEN
         IRG = DEB-1
         DO 4 I=1,NBNDZ
    4    ITRAV(I)   = NNCV(1,IRG+I)
*
         CALL CLASND (ITRAV,COOR,TRAV)
*
         DO 5 I=1,NBNDZ
    5    NNCV(1,IRG+I) = ITRAV(I)
      END IF
    6 CONTINUE
C
      NBNDZ = 0
C
C - - RECHERCHE DE CONDITIONS MIXTES, C'EST A DIRE DE NOEUDS AYANT ETE
C - - DECLARES A LA FOIS COMME SUPPORTANT UNE CONDITION AUX LIMITES ET
C - - CHANGEANT DE BASE : MIXBLR (POUR CES NOEUDS-LA, LE NUMERO DE ZONE
C - - DE CONTACT EST NEGATIF)
C
      DO 7 I=1,NB
      ND = BDC3(2,I)
      DO 7 J=1,NBNC
      IF (NNCV(1,J).EQ.ND)  THEN
         MIXBLR = .TRUE.
         IF (NNCV(2,J).GT.0)  NNCV(2,J) = -NNCV(2,J)
      END IF
    7 CONTINUE
C
      END
