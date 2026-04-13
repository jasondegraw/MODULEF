      SUBROUTINE CALPRO(NTDL,ITYPE,MTAB4,MTAB5,ITAB)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : REMPLIR ITAB
C   ---   ITYPE = 0 MATRICE ' MUA ' , ITYPE = 1 MATRICE ' AMAT '
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : PL GEORGE  INRIA 1984
C   ...................................................................
      DIMENSION MTAB4(*),MTAB5(*),ITAB(2,*)
      COMMON/UNITES/LECTEU,IMPRIM,IFIL(30)
  100 FORMAT(' %% ERREUR CALPRO : STOCKAGE NON TRAITE ')
      K = 1
C    MATRICE DE STOCKAGE TYPE ' AMAT '
      IF ( ITYPE .EQ. 1 ) THEN
         DO 2 I=1,NTDL
            NDIAG = MTAB4(I+1)
            LONG  = NDIAG - MTAB4(I)
            DO 1 J=1,LONG
               NCOL = MTAB5( NDIAG - LONG + J )
               ITAB(1,K) = I
               ITAB(2,K) = NCOL
               K = K + 1
    1       CONTINUE
    2    CONTINUE
C    MATRICE DE STOCKAGE TYPE ' MUA '
      ELSE IF ( ITYPE .EQ. 0 ) THEN
         DO 4 I=1,NTDL
            NDIAG = MTAB4(I+1)
            LONG  = NDIAG - MTAB4(I)
            DO 3 J=1,LONG
               NCOL = I - LONG + J
               ITAB(1,K) = I
               ITAB(2,K) = NCOL
               K = K + 1
    3       CONTINUE
    4    CONTINUE
      ELSE
         WRITE (IMPRIM,100)
         STOP
      END IF
      END
