      SUBROUTINE TRAXND(M,NOM,NTYP,IA,L)
C  **************************************************  C
C                                                      C
C             SP  TRAXND                               C
C             ----------                               C
C  **************************************************  C
C BUT: REPERER PARMI LES TABLEAUX ASSOCIES A LA S.D.   C
C ---  COOR LE TABLEAU DES AXES NODAUX                 C
C                                                      C
C PARAMETRES D ENTREE:                                 C
C -------------------                                  C
C      M: SUPER TABLEAU DE TRAVAIL                     C
C PARAMETRES RESULTATS:                                C
C --------------------                                 C
C    NOM: NOM DU TABLEAU                               C
C   NTYP: TYPE DU TABLEAU                              C
C     IA: ADRESSE DU TABLEAU DANS M                    C
C      L: NOMBRE DE MOTS DU TABLEAU                    C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++ C
C                                                      C
C PROGRAMMEURS: CLAUDIA CHINOSI - DONATELLA MARINI     C
C               IAN-CNR   PAVIA, DECEMBRE 1980         C
C                                                      C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++ C
      CHARACTER*4 CHAR4
      DIMENSION M(*),NTITRE(18),ICOMM(18)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALCOOR/NECOOR,NCOO0,IACOO0,LCOO0,
     +                     NCOO1,IACOO1,LCOO1,
     +                     NCOO2,IACOO2,LCOO2,
     +                     NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
  100 FORMAT(//2X,'ATTENTION TRAXND: LE TABLEAU DES AXES NODAUX N EST PA
     +S PARMI LES TABLEAUX ASSOCIES A LA S.D. COOR'/20X,'AXES NODAUX=AXE
     +S GLOBAUX EN TOUS LES NOEUDS'//)
C
      CALL TRCHTA('LES DIRECTIONS DES AXES  NODAUX EN CHAQUE NOEUD',
     +   ICOMM, 18)
      NTCOOR=M(IACOO0+31)
      I=0
      DO 3 J=1,NTCOOR
      NOM=M(IACOO1+I)
      DO 1 K=1,18
    1 NTITRE(K)=M(IACOO1+I+3+K)
      DO 2 K=1,18
    2 IF(NTITRE(K).NE.ICOMM(K)) GO TO 3
      GO TO 4
    3 I=I+22
      WRITE (IMPRIM,100)
      IA=1
      L=1
      RETURN
    4 CONTINUE
      CALL TROUVE(NTYP,CHAR4(NOM),IA,L,N,M)
      END
