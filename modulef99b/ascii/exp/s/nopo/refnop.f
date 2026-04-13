      SUBROUTINE REFNOP(M,XM,DM,NFNOPE,NINOPE,NREFE,INDIC,LINDIC)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : RETROUVER LES ELEMENTS DE FACE REFERENCEE NREFE  .NDIM = 3
C  ---        '       '     '     D' ARETE REFERENCEE NREFE .NDIM = 2
C          RANGER LEUR NUMERO DANS LE TABLEAU INDIC .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM,DM   : LE SUPER TABLEAU
C  NF(NI)NOPE: LA S.D. E. NOPO
C  NREFE     : NUMERO DE LA REFERENCE INCRIMINEE
C  OUT :
C  ---
C  INDIC     : TABLEAU DES NUMEROS DES ELEMENTS RETENUS
C  LINDIC    : LONGUEUR DE CE TABLEAU
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   P.L. GEORGE .  INRIA .  JUIN 82 .
C  ..................................................................
      DOUBLE PRECISION DM(*)
      REAL XM(*)
      INTEGER M(*),NZNOPO(19),INDIC(*),NTOT(7),NFAC(7),NARE(7)
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFIL(3)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
      DATA NARE/ 0, 1, 3, 4,     6,  9, 12/
      DATA NFAC/ 0, 0, 0, 0,     4,  5,  6/
      DATA NTOT/ 1, 3, 6, 8,    14, 20, 26/
  100 FORMAT(1X,78('&')/' MODULE REFNOP : ',20A4/1X,78('&'))
  110 FORMAT('  REFERENCE NUMERO  :         ',I6)
  120 FORMAT('  NOMBRE D ELEMENTS RETENUS  :',I6)
  130 FORMAT(//4X,'NUMEROS DE CES ELEMENTS'//(10I6))
  140 FORMAT(1X,78('&')/' FIN DU MODULE REFNOP'/1X,78('&'))
C
      IMPRIM = IINFO('IMPRIMANTE')
      IF (IMPRE.GT.0) WRITE (IMPRIM,100) NTITRE
      IF (IMPRE.GT.1) WRITE (IMPRIM,110) NREFE
C
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPO,ICNOPO)
      IANOP2 = M( ICNOPO + 8 )
      NE = M(IANOP2 + 4)
C      NP = M(IANOP2 + 21)
C      NOE= M(IANOP2 + 14)
C
C     ------    ADRESSAGES   ------
C     ON MAJORE LE NBRE DE NOEUDS ( DONC DE POINTS ) PAR 20 ...
C
      NDIM  = M(IANOP2)
      NOE23 = NDIM * 20
      CALL READRE(2,'XCOO',IACOO,NOE23,M,NRET)
      NOE2  = 2 * 20
      CALL READRE(1,'AUX ',IANOE,NOE2,M,NRET)
      IAPOI = IANOE + 20
      LREF  = 26
      CALL READRE(1,'NREF',IAREF,LREF,M,NRET)
C
      LINDIC = 0
      IANOP5 = M( ICNOPO + 17 )
      IA     = IANOP5
      DO 10 J=1,NE
         CALL CLNOPO(M,M,IANOP2,IANOP4,IA,NCGE,NDSDE,NNO,M(IANOE),
     +               NPO,M(IAPOI),XM(IACOO),M(IAREF))
         LONG  = NTOT(NCGE)
         ITEST = 0
         DO 1 K=1,LONG
            IF ( M(IAREF+K-1) .NE. 0 ) ITEST = 1
    1    CONTINUE
         IF ( ITEST .EQ. 0 ) GO TO 10
         IDEB = LONG - NFAC(NCGE) + 1
         IF ( NDIM .EQ. 2) IDEB = LONG - NARE(NCGE) + 1
         DO 2 K=IDEB,LONG
            IF ( M(IAREF+K-1) .NE. NREFE ) GO TO 2
            LINDIC = LINDIC + 1
            INDIC(LINDIC) = J
            GO TO 3
    2    CONTINUE
    3    CONTINUE
   10 CONTINUE
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,120) LINDIC
      IF ( LINDIC .EQ. 0 ) GO TO 11
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,130) (INDIC(J),J=1,LINDIC)
   11 CALL TUER('XCOO',M)
      CALL TUER('AUX ',M)
      CALL TUER('NREF',M)
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,140)
      END
