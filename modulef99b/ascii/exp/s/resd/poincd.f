      SUBROUTINE POINCD(M,DM,V,IAGEN,IAADR,IANFRO,IAFRON,IACOEF,
     +                  ICMUA,ICAMAT,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. D HENNEZEL INRIA 1991
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NBRESD = 16,EPS =1.E-06,NITMAX=600,NBORT=500)
      DOUBLE PRECISION DDOT,D,DM1,RESIDU,UN,ZERO,RO,D0
      DOUBLE PRECISION DM,RN,Y,V
      DIMENSION ICMUA(NBRESD),ICAMAT(NBRESD),
     &          RN(500),DM(*),M(*),V(*),Y(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(29),IMPRE,IFILL(3)
  150 FORMAT(' -- ERREUR POINCAD : LE SYSTEME NE CONVERGE PAS APRES ',  #F
     &        I4,' ITERATIONS')                                         #F
C 150 FORMAT(' -- ERROR POINCAD : THE SYSTEM DOES NOT CONVERGE AFTER ', #GB
C    &        I4,' ITERATIONS')                                         #GB
C
      VTG  = 1.E+16
      IMPRE  = 0
      UN   = 1.
      ZERO = 0.
C
      NTY    = M(IAGEN+3)
      NDSD   = M(IAGEN)
C      NDIM   = M(IAGEN+4)    OPTIM
C      ND     = M(IAGEN+5)     OPTIM
      CALL TYPMOT(NTY,NBREMO)
C
C ***** LES TABLEAUX DE TRAVAIL ******
C
C     TABLEAUX LOCAUX PAR SOUS-DOMAINE
C     --------------------------------
      NDGLO  = M(IAADR+NDSD)
      CALL READRE(NTY,':U',IAU,NDGLO*NBREMO,M,N)
      CALL READRE(NTY,':Z',IAZ,NDGLO*NBREMO,M,N)
      CALL READRE(NTY,':PSI',IAPSI,NDGLO*NBREMO,M,N)
      CALL READRE(NTY,':PHI',IAPHI,NDGLO*NBREMO,M,N)
      LFRON = M(IAGEN+2)
      CALL READRE(NTY,':TRA',IATRA,LFRON*NBREMO,M,N)
C
C     TABLEAUX GLOBAUX
C     ----------------
      IGLOB  = M(IAGEN+1)
      IGLOBD = IGLOB*NBREMO
      CALL READRE(NTY,':R',IAR,IGLOB*NBREMO,M,N)
      CALL READRE(NTY,':LVG',IALVG,IGLOB*NBREMO*NBORT,M,N)
      CALL READRE(NTY,':WG',IAWG,IGLOB*NBREMO*NBORT,M,N)
      CALL READRE(NTY,'PSIG',IAPSIG,IGLOB*NBREMO,M,N)
      CALL READRE(NTY,'PHIG',IAPHIG,IGLOB*NBREMO,M,N)
      CALL READRE(NTY,':SOL',IASOL,IGLOB*NBREMO,M,N)
C
C     TABLEAUX LOCAUX DE DIM GLOBALE
C     ------------------------------
      CALL READRE(NTY,':LV',IALV,IGLOB*NDSD*NBREMO,M,N)
      CALL READRE(NTY,':W',IAW,IGLOB*NDSD*NBREMO,M,N)
C
C *** INITIALISATION
C     --------------
C DONNEE INITIALE DANS LVG
C
      CALL DSCAL(IGLOB,ZERO,M(IASOL),1)
      CALL DCOPY(IGLOB,V,1,M(IALVG),1)
      CALL DSCAL(IGLOB,-UN,M(IALVG),1)
C
      CALL DCOPY(IGLOB,M(IALVG),1,M(IAR),1)
      DO 3 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA6 = M(M(ICMUA(NDS)+5)+1)
           IFR    = M(IANFRO+NDS-1) *NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           IADE   = M(IAADR+NDS-1)*NBREMO
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           ICOND  = 2
           CALL DSCAL(NTDL,ZERO,M(IAPHI+IADE),1)
           CALL LIMID(ICOND,NTDL,M(IAPHI+IADE),IGLOB,M(IALVG),
     &              NOEFI,M(IFRO),M(IACOEF+IFR),VTG)
           CALL DRCR1D(M(IAMUA4),M(IAMUA6),M(IAPHI+IADE),NTDL,1,3,
     &                 M(IAPHI+IADE))
           CALL DPROV(NOEFI,M(IFRO),M(IACOEF+IFR),IGLOB,
     &               M(IAW+(NDS-1)*IGLOBD),NTDL,M(IAPHI+IADE))
 3    CONTINUE
C
      CALL DSCAL(IGLOB,ZERO,M(IAWG),1)
      DO 21 NDS = 1,NDSD
          CALL DAXPY(IGLOB,UN,M(IAW+(NDS-1)*IGLOBD),1,M(IAWG),1)
  21   CONTINUE
      CALL DCOPY(IGLOB,M(IAWG),1,M(IAPHIG),1)
C      DM1 = 1     OPTIM
C
C **  CALCULER D0
C     ------------
      D = DDOT(IGLOB,M(IAPHIG),1,M(IALVG),1)
      D0 = D
      IAWG0  = IAWG
      IALVG0 = IALVG
      WRITE(IMPRIM,190) D0
190   FORMAT('   D0 : ',D13.4)
C ********************************************
C ***                                     ****
C ***                ITERATIONS           ****
C ***                                     ****
C ********************************************
      DO 4 NITER = 1,NITMAX
         DO 6 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA5 = M(ICMUA(NDS)+17)
           IFR    = M(IANFRO+NDS-1) * NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
           IFROG  = IFRO+NOEFI
           IADE   = M(IAADR+NDS-1) *NBREMO
           IAAMA4 = M(ICAMAT(NDS)+14)
           IAAMA5 = M(ICAMAT(NDS)+17)
           LAMA5  = M(ICAMAT(NDS)+18)
           IAAMA6 = M(ICAMAT(NDS)+20)
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           ICOND  = 1
           CALL DSCAL(NTDL,ZERO,M(IAZ+IADE),1)
           CALL LIMID(ICOND,NTDL,M(IAZ+IADE),IGLOB,M(IAWG),
     &              NOEFI,M(IFRO),M(IACOEF+IFR),VTG)
           CALL DRCH1D(M(IAMUA4),M(IAMUA5),M(IAZ+IADE),NTDL,1,2,
     &                 M(IAZ+IADE))
           CALL MULTID(M(IAAMA4),LAMA5,M(IAAMA5),M(IAAMA6),
     &                 M(IATRA+IFR),M(IAZ+IADE),NOEFI,NTDL)
           CALL SCATED(NOEFI,M(IALV+(NDS-1)*IGLOBD),M(IFROG),
     &                 M(IATRA+IFR))
  6      CONTINUE
C
C ***    CALCULER LVG = SOMME SUR LES SOUS-DOMAINES DE LV
C        ------------
         CALL DSCAL(IGLOB,ZERO,M(IALVG),1)
         DO 7 NDS = 1,NDSD
             CALL DAXPY(IGLOB,UN,M(IALV+(NDS-1)*IGLOBD),1,M(IALVG),1)
  7      CONTINUE
         DO 8 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA6 = M(M(ICMUA(NDS)+5)+1)
           IFR    = M(IANFRO+NDS-1) *NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
C           IFROG  = IFRO+NOEFI     OPTIM
           IADE   = M(IAADR+NDS-1) *NBREMO
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           ICOND  = 2
           CALL DSCAL(NTDL,ZERO,M(IAPSI+IADE),1)
           CALL LIMID(ICOND,NTDL,M(IAPSI+IADE),IGLOBD,M(IALVG),
     &              NOEFI,M(IFRO),M(IACOEF+IFR),VTG)
           CALL DRCR1D(M(IAMUA4),M(IAMUA6),M(IAPSI+IADE),NTDL,1,3,
     &                 M(IAPSI+IADE))
           CALL DPROV(NOEFI,M(IFRO),M(IACOEF+IFR),IGLOB,
     &               M(IAW+(NDS-1)*IGLOBD),NTDL,M(IAPSI+IADE))
 8      CONTINUE
C
         CALL DSCAL(IGLOB,ZERO,M(IAPSIG),1)
         DO 5 NDS = 1,NDSD
             CALL DAXPY(IGLOB,UN,M(IAW+(NDS-1)*IGLOBD),1,M(IAPSIG),1)
  5      CONTINUE
        RN(NITER) = DDOT(IGLOB,M(IAWG),1,M(IALVG),1)
        RO  = D/RN(NITER)
C        DM1 = D      OPTIM
C
C ***   CALCUL DE UN,PHI,RN
C       -------------------
         CALL DAXPY(IGLOB,-RO,M(IAWG),1,M(IASOL),1)
         CALL DAXPY(IGLOB,-RO,M(IAPSIG),1,M(IAPHIG),1)
         CALL DAXPY(IGLOB,-RO,M(IALVG),1,M(IAR),1)
             IAWG = IAWG +IGLOBD
             IALVG = IALVG +IGLOBD
             CALL DCOPY(IGLOB,M(IAPHIG),1,M(IAWG),1)
             DO 1000 I = NITER,1,-1
                D = DDOT(IGLOB,M(IALVG0+(I-1)*IGLOBD),1,M(IAWG),1)
                CALL DAXPY(IGLOB,-D/RN(I),M(IAWG0+(I-1)*IGLOBD),1
     &                     ,M(IAWG),1)
 1000        CONTINUE
             D = DDOT(IGLOB,M(IAWG),1,M(IAR),1)
C ---------------   DIRECTION DE DESCENTE  ----------
         RESIDU = SQRT(D/D0)
         WRITE(IMPRIM,160) NITER,D,RO,RESIDU
160      FORMAT(' -- ITERATION :',I3,' D, RO ',2(2X,G11.4),
     &          '  RESIDU : ',G11.4)
         IF ( RESIDU .LE. EPS) GO TO 17
   4  CONTINUE
C
C **** MESSAGE D'ERREUR
C
      WRITE(IMPRIM,150) NITMAX
      STOP
C
C **** SAUVEGARDE DES RESULTATS ****
C
 17    CONTINUE
       WRITE(IMPRIM,180) NITER,RESIDU
 180   FORMAT(2X,' LE SYSTEME CONVERGE APRES ',I4,' ITERATIONS.',
     &       ' RESIDU = ',G11.4)
C
C LA SOLUTION DANS Y
C
      CALL DCOPY(IGLOB,M(IASOL),1,Y,1)
C
      END
