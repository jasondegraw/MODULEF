      SUBROUTINE COBDC2(M,NFMAIL,NIMAIL,NFNDL1,NINDL1,
     +                  IETYNO,NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,NTYP,
     +                  IT5,XT6,DT6,CT6,NCLRL1,NCPT5,NCPT6,NMTRL1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  TRAITEMENT DE RELATIONS LINEAIRES EN PLAN DE SYMETRIE OU EQUIPOT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN:   M                SUPER TABLEAU
C        NFMAIL,NIMAIL
C        NFNDL1,NINDL1
C        IETYNO,NFTYNO,NITYNO
C        IEMPLR,NFMPLR,NIMPLR
C        NTYP
C        IT5             TABLEAU DE DESCRIPTION DES RL
C        XT6             TABLEAU DES COEFF DES RL
C        NCLRL1          -1 : PLAN DE SYMETRIE
C                        -2 : EQUIPOTENTIELLE  
C        NCPT5           LONGUEUR DE IT5 (A INCREMENTER)
C        NCPT6           LONGUEUR DE XT6 (A INCREMENTER)
C     (LECTEUR SUR NFDATA)
C  OUT:  IT5(1..N5LOC)   REMPLI POUR LA RL EN COURS
C        XT6(1..N6LOC)   REMPLI POUR LA RL EN COURS
C        NCLRL1          NOMBRE DE RL EFFECTIVES NECESSAIRES
C        NCPT5           INCREMENTE : NCPT5(SORTIE)=NCPT5(ENTREE)+N5LOC
C        NCPT6           INCREMENTE : NCPT6(SORTIE)=NCPT6(ENTREE)+N6LOC
C        NMTRL1          NOMBRE MAX DE TERME DES RL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C AUTEUR:   TECHSONIC  1994
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),NZMAIL(67),NZMPLR(19),IT5(*),XT6(*)
      DIMENSION NZTYNO(25),CR(4),RR(3)
      DOUBLE PRECISION CD(4),DD(3),DT6(*)
      COMPLEX CC(4),CT6(*)
      CHARACTER*4 MNEMOX
      
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')

C
      CALL TYPMOT(NTYP,NBREMO)
C---LECTURE SUR NFDATA DES REFERENCES
      CALL LIBENT(NBREF)
      IAREF = 0
      CALL READRE(1,':RSA',IAREF,NBREF,M,ICODE)
      DO 20 IREF=1,NBREF
 20      CALL LIBENT(M(IAREF+IREF-1))

C  RECHERCHE DES NUMEROS GLOBAUX DES NOEUDS QUI ONT POUR REFERENCE
C  LES REFERENCES STOCKEES DANS LE TABLEAU :RSA
C---CREATION OU RESTAURATION DE LA SD MPLR AVEC TOUTES LES REF
      IF (IEMPLR.EQ.0) THEN
         IEMPLR = 1
         CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NC,IC)
         IAMAI2 = NZMAIL( 9 )
         NDSR = M(IAMAI2+3)
         CALL READRE(1,':RF0',IARF0,NDSR,M,ICODE)
         DO 70 KK=1,NDSR
 70         M(IARF0+KK-1) = KK        
         CALL CALMAI(M,M(IARF0),NDSR,NTYP,NFMAIL,NIMAIL,
     +                NFNDL1,NINDL1,NFMPLR,NIMPLR,0)
         CALL INICSD(M,'MPLR',NIMPLR,NZMPLR,19,NCMPLR,ICMPLR)
         CALL TUER(':RF0',M)
      ELSE
         CALL SDREST(M,'MPLR',NFMPLR,NIMPLR,NZMPLR,19,NCMPLR,ICMPLR)
      END IF  
      IAMPL2 = M(ICMPLR + 8)
      IAMPL4 = M(ICMPLR + 14)
C
C  NOEFF = NB DE NOEUDS REFERENCES
C
      NOEFF = M(IAMPL2 + 4)
C--- :TYV  LISTE DES NOEUDS DE REFERENCE DONNEE (LONGUEUR MAJOREE)
      IATYIV = 0
      LTYIV = NOEFF
      CALL READRE(1,':TYV',IATYIV,LTYIV,M,NRET)
C
      NCPT = 0
      DO 22 IIR=1,NOEFF
C REFERENCE DU NOEUD I
         NREF = M(IAMPL4 + NOEFF + IIR -1)
         DO 25 JJR=1,NBREF
            IF (NREF.EQ.M(IAREF+JJR-1)) THEN
               NCPT = NCPT + 1
               M(IATYIV+NCPT-1) = M(IAMPL4 + IIR-1)
            END IF
   25    CONTINUE
   22 CONTINUE

C---CAS DE PLAN DE SYMETRIE
      IF (NCLRL1.EQ.-1) THEN
         CALL LIBENT(NDIM1)
         NDIM = NDIM1 - 1
         IF (NTYP.EQ.2) THEN
            DO 60 KK=1,NDIM1
 60         CALL LIBRSP(CR(KK))
         ELSE IF (NTYP.EQ.5) THEN
            DO 61 KK=1,NDIM1
 61         CALL LIBRDP(CD(KK))
         ELSE IF (NTYP.EQ.6) THEN
            DO 62 KK=1,NDIM1
 62         CALL LIBCSP(CC(KK))
         END IF
         
C LE NB DE RL = NB DE NOEUDS TROUVES
         NCLRL1 = NCPT 
         NMTRL1 = NDIM
         N5LOC = 0
         N6LOC = 1
         DO 30 IJ = 1,NCLRL1
            IT5(N5LOC+1) = NMTRL1
            DO 31 IJJ = 1, NMTRL1 
               IT5(N5LOC+2*IJJ) = M(IATYIV+IJ-1)
               IT5(N5LOC+2*IJJ+1)   = IJJ
   31       CONTINUE
            IF (NTYP.EQ.2) THEN
               CALL TRTATA(CR,XT6(N6LOC),NDIM1*NBREMO)
            ELSE IF (NTYP.EQ.5) THEN
               CALL TRTATA(CD,DT6((N6LOC-1)/2+1),NDIM1*NBREMO)
            ELSE IF (NTYP.EQ.6) THEN
               CALL TRTATA(CC,CT6((N6LOC-1)/2+1),NDIM1*NBREMO)
            END IF
            N6LOC = N6LOC + NDIM1*NBREMO
            N5LOC = N5LOC + 2*NDIM+1  
   30    CONTINUE                   


C---CAS D'EQUIPOTENTIELLE
      ELSE IF (NCLRL1.EQ.-2) THEN
         CALL LIBENT(NUINC)
         CALL LIBCAR(MNEMOX) 
         CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NC,IC)

C---SI LA S.D TYNO N EXISTE PAS LA CONSTRUIRE,SINON L'ADRESSER
         IF (IETYNO.NE.0) THEN
            CALL SDREST(M,'TYNO',NFTYNO,NITYNO,NZTYNO,25,NC,IC)
         ELSE
            CALL COTYNO(M,NFMAIL,NIMAIL,NFTYNO,NITYNO,0)
            CALL INICSD(M,'TYNO',NITYNO,NZTYNO,25,NC,IC)
            IETYNO = 1
         END IF
C---RECHERCHE A L AIDE DE LA SD TYNO DES TYPES DE NOEUDS
C---AYANT POUR INCONNUE NUINC ET POUR MNEMO MNEMOX   
         IATYN2 = NZTYNO(9)
         IATYN4 = NZTYNO(15)
         IATYN5 = NZTYNO(18)
         IATYN7 = NZTYNO(24)
         NTYNOE = M(IATYN2+1)
         IATTT  = 0
C---LA LONGUEUR DU TABLEAU :TTT EST MAJOREE
         LTTT   = (NTYNOE*2+1)
         CALL READRE(1,':TTT',IATTT,LTTT,M,NRET)
C---TABLEAU :OFR CONTENANT UNE DES REF , NUINC , MNEMOX
C---POUR APPEL A CHEINV
         NUREF1 = M(IAREF) 
         IOFR = 0
         LOFR = 3
         CALL READRE(1,':OFR',IOFR,LOFR,M,NRET)
         M(IOFR) = NUREF1
         M(IOFR+1) = NUINC
         M(IOFR+2) = ICHAR4(MNEMOX)
         CALL CHEINV(1,M(IOFR),M(IATYN4),M(IATYN5),NTYNOE,M(IATTT))
 
         IF ( NCPT.EQ.1 ) THEN
             WRITE(IMPRIM,1000)
             CALL ARRET(1000)
 1000        FORMAT( 1X,'%% ERREUR COBDC2 : 1 NOEUD POUR L EQUIPO')
         END IF
C        
         N5LOC  = 0
         N6LOC  = 1
         NCLRL1 = 0 
         IF (NTYP.EQ.2) THEN
            RR(1) = 0.
            RR(2) = 1.
            RR(3) = -1.
         ELSE IF (NTYP.EQ.5) THEN 
            DD(1) = 0.
            DD(2) = 1.
            DD(3) = -1.
         ELSE IF (NTYP.EQ.6) THEN 
            CC(1) = CMPLX(0.,0.)
            CC(2) = CMPLX(1.,0.)
            CC(3) = CMPLX(-1.,0.)
         END IF
C---BOUCLE SUR LES NOEUDS REFERENCES
         DO 50 II= 1,NCPT
           NONO = M(IATYIV + II -1)
C---TYPE DU NOEUD NONO
           NTYNE = M(IATYN7 + NONO -1)
C---NB DE TYPES DE NOEUDS QUI CONTIENNENT L'INCONNUE NUINC
           NBTNOE = M(IATTT)
           DO 45 IIK = 1,NBTNOE
              IF ( NTYNE.EQ.M(IATTT+2*IIK) ) THEN
                 NCLRL1 = NCLRL1 + 1 
                 IF ( NCLRL1.EQ.1) THEN
                    NOE1  = NONO
                    NUDL1 = M(IATTT + 2*IIK -1)
                 ELSE 
                    IT5(N5LOC+1) = 2 
                    IT5(N5LOC+2)  = NONO
                    IT5(N5LOC+3)  = M(IATTT + 2*IIK - 1)
                    IT5(N5LOC+4)  = NOE1
                    IT5(N5LOC+5)  = NUDL1
                    IF (NTYP.EQ.2) THEN
                       CALL TRTATA(RR,XT6(N6LOC),3)
                    ELSE IF (NTYP.EQ.5) THEN
                       CALL TRTATA(DD,DT6((N6LOC-1)/2+1),6)
                    ELSE IF (NTYP.EQ.6) THEN
                       CALL TRTATA(CC,CT6((N6LOC-1)/2+1),6)
                    END IF 
                    N5LOC = N5LOC + 5
                    N6LOC = N6LOC+3*NBREMO
                 END IF
                 GOTO 50
              END IF
  45       CONTINUE              
  50     CONTINUE          

C---NB DE RL 
         NCLRL1 = NCLRL1 -1  
         NMTRL1 = 2       
         CALL TUER(':TTT',M)
         CALL TUER(':OFR',M) 
      END IF
      NCPT6 = NCPT6 + N6LOC -1
      NCPT5 = NCPT5 + N5LOC
      CALL TUER(':TYV',M)
      CALL TUER(':RSA',M)
      RETURN
      END
