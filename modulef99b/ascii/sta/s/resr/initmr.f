      SUBROUTINE  INITMR(M,NBLOCB,NB3,N,NOPAGB,IAPAGB,LPAGEB,NFBD,NEB,
     +IGRAND,NO,JPAG,NSMA,NDSM,NINIT,A,XM)
C **********************************************************************
C                            INITMR
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C  SI MINIT=0  PLACE LE SECOND MEMBRE B (SUR M.S. A ACCES DIRECT
C  DE LA LIGNE NO A LA LIGNE NO+NSMA  DANS LE TABLEAU A(NSMA,NSMA)
C  OPERATION INVERSE  SI NINIT=1
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DIMENSION M(*),XM(*),IAPAGB(*),NOPAGB(*),NB3(*),A(NSMA,*)
      NO1=NO
      NDB=NB3(NBLOCB+1)
      DO 1   I1=1,NSMA
      IF(NO1.GT.NDB) RETURN
      CALL  NUPAGE(M,NBLOCB,NB3,N,NOPAGB,IAPAGB,LPAGEB,NFBD,NEB,
     +IGRAND,NO1,JPAG,NPMC,IA,LDECAL)
         DO 4 J1=1,NDSM
            IF(NINIT)  2,2,3
    2         A(I1,J1)=XM(IA-1+ (LDECAL-1)*NDSM+J1)
             GOTO 4
    3         XM(IA-1+(LDECAL-1)*NDSM +J1) =A(I1,J1)
    4 CONTINUE
    1     NO1=NO1+1
      END
