      SUBROUTINE CALPNT(NTDL,NIVEAU,MAMAT5,NCODSA,MAT4,MAT5,
     S                  MAC4,MAC5,IAUX1,MAC7,IAUX2,IAUX3)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. CALPNT
C                    -----------
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP CALCULE LES POINTEURS DE LA MATRICE DE
C ----  PRECONDITIONNEMENT ASSOCIEE A LA FACTORISATION DE
C       GAUSS INCOMPLETE DE A SUIVANT LA NOTION DE NIVEAU
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   NTDL      : LE RANG DU SYSTEME
C   NIVEAU    : PARAMETRE DE FACTORISATION INCOMPLETE
C   MAMAT5    : MAJORATION DU NOMBRE DE COEFFICIENTS DE MAC6
C   NCODSA    : MODE DE STCOKAGE DE LA MATRICE
C   MAT4,MAT5 : LES POINTEURS ASSOCIES
C   IAUX1,2,3 : TABLEAUX DE TRAVAIL
C
C   PARAMETRE DE SORTIE:
C   -------------------
C   MAC4,MAC5,MAC7 : LES POINTEURS ASSOCIES
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MAT4(*),MAT5(*),IAUX1(*),IAUX2(*),IAUX3(*)
      DIMENSION MAC4(*),MAC5(*),MAC7(NTDL)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
C
C     INITIALISATION DES POINTEURS
C     ----------------------------
C
      IMPR1=IABS(IMPRE)

      CALL CALPN1(NTDL,NCODSA,MAT4,MAT5,MAC4,MAC5,IAUX1)
      CALL CALPN2(NTDL,MAC4,MAC5,MAC7)
C
C     BOUCLE SUR LE NIVEAU
C     --------------------
C
      DO 3 NIV=1,NIVEAU
         NZ = MAC4(NTDL+1)
         CALL CALPN3(NTDL,MAC4,MAC5,MAC7,IAUX1,IAUX2,IAUX3,MAMAT5)
         CALL CALPN2(NTDL,MAC4,MAC5,MAC7)
         IF (MAC4(NTDL+1).EQ.NZ) THEN
            WRITE(IMPRIM,2000) NIV
            GO TO 4
         END IF
3     CONTINUE
4     IF (NCODSA.GE.0) THEN
         CALL CALPN4(NTDL,MAC4,MAC5,MAC7)
      END IF
C
C     IMPRESSIONS
C     -----------
C
      IF(IMPR1.GE.3) THEN
      WRITE(IMPRIM,1000) NTDL,MAT4(NTDL+1),NIVEAU,MAC4(NTDL+1)
      ENDIF
C
C1000 FORMAT(' NUMBER OF UNKNOWNS',T41,I8,/,                            #GB
C    S       ' NUMBER OF NONZEROS  OF A ',T41,I8,/,                     #GB
C    S       ' INCOMPLETE FACTORISATION  AT LEVEL',T41,I8,/,            #GB
C    S       ' NUMBER OF  NONZEROS OF CA',T41,I8)                       #GB
C2000 FORMAT(' FULL FACTORISATION  AT LEVEL',T41,I8)                    #GB
C
 1000 FORMAT(' NOMBRE D''INCONNUES',T41,I8,/,                           #F
     S       ' NOMBRE DE COEFFICIENTS NON NULS DE A ',T41,I8,/,         #F
     S       ' FACTORISATION INCOMPLETE DE NIVEAU',T41,I8,/,            #F
     S       ' NOMBRE DE COEFFICIENTS NON NULS DE CA',T41,I8)           #F
 2000 FORMAT(' FACTORISATION COMPLETE AU NIVEAU',T41,I8)                #F
      END
