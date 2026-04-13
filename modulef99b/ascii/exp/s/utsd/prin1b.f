      SUBROUTINE PRIN1B(M,B,DB,B0,B1,B2,B3 ,NFNDL1,NOE,TSIO,
     +                  TYNO,ITAB,IND2,NDSM,ITA1,INDI,IMPR1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPELE PAR PRINTB
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER B1,B0,B2,B3,TYNO,TSIO,TYPNO
      DIMENSION M(*),B0(*),B1( *),B2( *),B3(*),
     +          TSIO(*),ITAB(*),TYNO(*),B(NDSM,*),ITA1(*),INDI(*)
      DOUBLE PRECISION DB(NDSM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  110 FORMAT(1X,' TABLEAU B2'/2X,10('-')/
     +' TYPE DU TABLEAU',T57,': ',I6,2X,2A4/
     +' NOMBRE DE SES INDICES',T57,': ',I6/
     +' NOMBRE DE CAS DE CHARGE',T57,': ',I6/
     +' VALEUR MAXIMALE DU SECOND INDICE POUR UN SEGMENT',T57,': ',I6/
     +' CODE DE TRAITEMENT (1:PAGES DE MEME TAILLE,0:SINON)',T57,': ',I6
     +/' NOMBRE DE PAGES DE B4',T57,': ',I6/
     +' NOMBRE DE NOEUDS ',T57,': ',I6/
     +' NOMBRE DE TABLEAUX B DANS CETTE S.D. B',T57,': ',I6/
     +' NOMBRE CONSTANT DE D.L. PAR NOEUD , 0 SINON',T57,': ',I6/
     +' NOMBRE TOTAL DE D.L. OU LONGUEUR D UNE PAGE DE B',T57,': ',I6/
     +' CODE DE STOCKAGE DE B',T57,': ',I6)
  120 FORMAT(1X,' TABLEAU B3'/2X,10('-')/' CE TABLEAU DONNE '
     +      ,'LE NUMERO DU DERNIER NOEUD DU (I-1) EME SEGMENT'//
     +      5(' B3( ',I3,' ) = ',I3,2X))
  130 FORMAT(/'  NOEUD : ',I5/)
  140 FORMAT(4X,'+++  ',4A4,'  +++')
  150 FORMAT(4X,'D.L. : ',I5,3X,A4,(T29,'*',4(' SM',I3,':',G15.7,
     +          ' *')))
  160 FORMAT(' %% ERREUR PRIN1B : LE NUMERO DU DERNIER D.L. DU NOEUD ',
     +       I5,'EST ',I5,'DANS LE CALCUL ET ',I5,'DANS NDL'/)
C
      IF ( IMPR1 .EQ. 0 ) RETURN
      IMPR = ABS(IMPR1)
C     --  IMPRIMER LE TABLEAU  B1 ET B0  --
      IF(IMPR.GE.2) CALL IMTA01(M,B1,B0,IMPR)
C     --  IMPRIMER LE TABLEAU B2  --
      NTYB = B2(1)
      CALL TYPCLA(B2(1),NM1,NM2)
      WRITE (IMPRIM,110) B2(1),NM1,NM2,(B2(I),I=2,11)
      IF(IMPR.LT.4) RETURN
C
C IMPRIMER LE TABLEAU B3
      NBLOC1=B2(6)+1
      WRITE (IMPRIM,120) (I,B3(I),I=1,NBLOC1)
C  BOUCLE SUR LES NOEUDS
C     NODL:NUMERO DU DEGRE DE LIBERTE
      NODL=0
      IF(IMPR.LT.5)RETURN
      NOEF=10
      IF(IMPR.GE.7)NOEF=NOE
      DO 1  I=1,NOEF
         WRITE (IMPRIM,130) I
C        RETROUVER LES CARACTERISTIQUES DU NOEUD
         TYPNO=TYNO(I)
         ND1=INDI(TYPNO)
         ND2=INDI(TYPNO+1)
         IT=ND1
C
 1000    IT=IT+1
C        INC:NO DE L'INCONNUE VARIATIONNELLE
         INC=ITA1(IT)
         WRITE (IMPRIM,140) (TSIO(4*(INC-1)+J),J=1,4)
         IT=IT+1
C        NDE:NOMBRE DE D.L. DE L'INCONNUE VARIATIONNELLE
         NDE=ITA1(IT)
         DO 2  K=1,NDE
            NODL=NODL+1
            IT=IT+1
            IF ( NTYB .EQ. 2 ) THEN
               WRITE (IMPRIM,150) NODL,ITA1(IT),(N,B(N,NODL),N=1,NDSM)
            ELSE IF ( NTYB .EQ. 5 ) THEN
               WRITE (IMPRIM,150) NODL,ITA1(IT),(N,DB(N,NODL),N=1,NDSM)
            ELSE
               STOP
            END IF
    2    CONTINUE
C
         IF(IT.NE.ND2) GO TO 1000
C        VERIFICATION
         IF(NODL.EQ.NDL(I+1)) GO TO 1
         N1=NDL(I+1)
         WRITE (IMPRIM,160) I,NODL,N1
         STOP
    1 CONTINUE
      END
