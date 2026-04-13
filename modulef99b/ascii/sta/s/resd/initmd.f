      SUBROUTINE INITMD(M,NBLOCB,NB3,N,NOPAGB,IAPAGB,LPAGEB,NFBD,NEB,
     +IGRAND,NO,JPAG,NSMA,NDSM,NINIT,A,DM)
C **********************************************************************
C                            INITMD
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C  VERSION DOUBLE PRECISION
C  SI MINIT=0  PLACE LE SECOND MEMBRE B (SUR M.S. A ACCES DIRECT
C  DE LA LIGNE NO A LA LIGNE NO+NSMA  DANS LE TABLEAU A(NSMA,NSMA)
C  OPERATION INVERSE  SI NINIT=1
C  PARAMETRE  D  ENTREE
C -----------------------
C  PARAMETRE DE SORTIE
C -----------------------
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION DM,A
      DIMENSION M(*),DM(*),IAPAGB(*),NOPAGB(*),NB3(*),A(NSMA,*)
      NO1=NO
      NDB=NB3(NBLOCB+1)
      DO 1   I1=1,NSMA
      IF(NO1.GT.NDB) RETURN
      CALL  NUPAGE(M,NBLOCB,NB3,N,NOPAGB,IAPAGB,LPAGEB,NFBD,NEB,
     +IGRAND,NO1,JPAG,NPMC,IA,LDECAL)
         IA=(IA-1)/2
         DO 4 J1=1,NDSM
            IF(NINIT)  2,2,3
    2       A(I1,J1)=DM(IA   + (LDECAL-1)*NDSM +J1)
             GOTO 4
    3       DM(IA   + (LDECAL-1)*NDSM+J1) = A(I1,J1)
    4 CONTINUE
    1     NO1=NO1+1
      END
