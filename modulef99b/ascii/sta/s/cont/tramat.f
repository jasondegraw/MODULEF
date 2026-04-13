      SUBROUTINE TRAMAT (M)
C
C***********************************************************************
C     BUT : PROBLEMES DE CONTACT/FROTTEMENT :
C           POUR UN PROBLEME A MATRICE MORSE SYMETRIQUE (S.D. AMAT),
C           PASSAGE A UNE FORME 'NON SYMETRIQUE' PAR COMPLETION DES
C           LIGNES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1991                    :
C-----------------------------------------------------------------------
C
      LOGICAL SDEX
      CHARACTER*4     CHAR4*4
      INTEGER         M(*),NCAMAT(22)
      COMMON /ALAMAT/ NEAMAT ,NAMA0,IAMAT0,LAMAT0, NAMA1,IAMAT1,LAMAT1,
     .                        NAMA2,IAMAT2,LAMAT2, NAMA3,IAMAT3,LAMAT3,
     .                        NAMA4,IAMAT4,LAMAT4, NAMA5,IAMAT5,LAMAT5,
     .                        NAMA6,IAMAT6,LAMAT6
      COMMON /CTFPAR/ NTDL,NIPAR1(14)
      EQUIVALENCE     (NCAMAT(1),NEAMAT)
C
      CALL READRE (1,'**T4',IAT4,  NTDL+1,M,NSS)
      CALL READRE (1,'**T5',IAT5,2*LAMAT5,M,NSS)
      CALL READRE (5,'**T6',IAT6,2*LAMAT6,M,NSS)
      NTCOEF = M(IAMAT2+2)
C
      CALL NWAMAT (M(IAMAT4),M(IAMAT5),M(IAMAT6),
     .             M(IAT4  ),M(IAT5  ),M(IAT6  ),NTCOEF)
C
      CALL TUER  ('**T4',M)
      NMOA56 = 3*NTCOEF
      LAMAT5 = NTCOEF
      LAMAT6 = 2*NTCOEF
*
      CALL READRE (1,CHAR4 (NAMA5),IAMAT5,LAMAT5,M,NSS)
      CALL TRTATA (M(IAT5),M(IAMAT5),LAMAT5)
      CALL TUER   ('**T5',M)
*
      CALL READRE (5,CHAR4 (NAMA6),IAMAT6,LAMAT6,M,NSS)
      CALL TRTATA (M(IAT6),M(IAMAT6),LAMAT6)
      CALL TUER   ('**T6',M)
C
      M(IAMAT2+2) = NTCOEF
      M(IAMAT2+3) = NMOA56
      M(IAMAT2+5) = -1
      CALL RETORN (M,9,NFAMAT,NIAMAT,SDEX)
      CALL SAUCSD (M,'AMAT',NIAMAT,NCAMAT,22,NCSD,IACSD)
C
      END
