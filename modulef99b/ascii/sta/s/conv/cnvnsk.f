       SUBROUTINE CNVNSK(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CREATION DES DONNEES POUR NSKINC
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC
      DOUBLE PRECISION ANU,AK2,AK3,ALPHA,EPS
C
      IMPRIM = IINFO('I')
    1 WRITE (IMPRIM,330)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFDATA)
      CALL OUVRIR(NFDATA,NOMFIC,' ',0,IOSTAT)
      IF (IOSTAT .NE. 0) GOTO 1
      REWIND NFDATA
      WRITE (IMPRIM,183)
      CALL LIBCAR(NOMFIC)
      WRITE(NFDATA,2000) NOMFIC
      WRITE (IMPRIM,182)
      CALL LIBCAR(NOMFIC)
      WRITE(NFDATA,2010) NOMFIC
C
      WRITE (IMPRIM,181)
      CALL LIBCAR(NOMFIC)
      WRITE(NFDATA,2020) NOMFIC
      WRITE(IMPRIM,1000)
      CALL LIBENT(IOPT)
      IOPT = MAX(1,IOPT)
      IOPT = MIN(0,IOPT)
      WRITE(NFDATA,'(1X,I6,T50,A)') IOPT,'$ IOPT'
      WRITE(IMPRIM,1001)
      CALL LIBRDP(ANU)
      CALL LIBRDP(AK2)
      CALL LIBRDP(AK3)
      WRITE(NFDATA,'(1X,3D15.6,T50,A)') ANU,AK2,AK3,'$ ANU  AK2 AK3'
      WRITE(IMPRIM,1003)
      CALL LIBENT(NCOI)
      CALL LIBENT(NTMA)
      CALL LIBENT(NIGR)
      WRITE(NFDATA,'(1X,3I6,T50,A)') NCOI,NTMA,NIGR,'$ NCOI  NTMA NIGR'
      WRITE(IMPRIM,1004)
      CALL LIBRDP(ALPHA)
      WRITE(NFDATA,'(1X,D15.6,T50,A)') ALPHA,'$ ALPHA'
      WRITE(IMPRIM,1005)
      CALL LIBRDP(EPS)
      WRITE(NFDATA,'(1X,D15.6,T50,A)') EPS,'$ EPS'
      WRITE(IMPRIM,1006)
      CALL LIBENT(NITERS)
      WRITE(NFDATA,'(1X,I6,T50,A)') NITERS,'$ NITERS'
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR',             #GB
C    + ' NSKINC ',/,79('*'),/)                                          #GB
C 181 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. B (VELOCITY) ? ')        #GB
C 182 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. B (PRESSURE) ? ')        #GB
C 183 FORMAT(' -- FILE NAME OF THE INPUT D.S. TABM  ? ')                #GB
C 330 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C1000 FORMAT(' -- INITIAL SOLUTION CALCULATED : 1',/                    #GB
C    +       '    INITIAL SOLUTION ZERO       : 0 ?')                   #GB
C1001 FORMAT(' -- INITIAL VISCOSITY (ANU) ? ',/,' -- FINAL VISCOSITY'   #GB
C    +    ,'(AK2) ?',/,' -- STEP DIVISION TO ATTAIN THE',               #GB
C    +        'FINAL VISCOSITY (AK3) ?')                                #GB
C1003 FORMAT(' -- NUMBER OF ITERATIONS OF ALTERNATIVE DIRECTION ',      #GB
C    +    '(NCOI) ?'                                                    #GB
C    +,/,' --NUMBER OF ITERATIONS FOR ONE VISCOSITYY VALUE',            #GB
C    + ' (NTMA) ?',/,' -- NIGR NUMBER OF ITERATIONS OF THE CONJUGATE',  #GB
C    + ' GRADIENT',' (NIGR)  ?')                                        #GB
C1004 FORMAT(' -- PARAMETER OF THE ALTERNATIVE DIRECTION METHOD',       #GB
C    +        ' (ALPHA)  ?')                                            #GB
C1005 FORMAT(' -- TERMINATION PARAMETER (EPS) ?')                       #GB
C1006 FORMAT(' -- PARAMETER FOR SAVING OF SOLUTION (NITER) ?')          #GB
C2000 FORMAT(1X,A,T50,'$ FILE NAME OF INPUT D.S. TABM')                 #GB
C2010 FORMAT(1X,A,T50,'$ FILE NAME OF OUTPUT D.S. B PRESSURE')          #GB
C2020 FORMAT(1X,A,T50,'$ FILE NAME OF OUTPUT D.S. B VELOCITY')          #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES ',      #F
     + 'DE NSKINC ',/,79('*'),/)                                        #F
  181 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. B (VITESSE) ? ')          #F
  182 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. B (PRESSION) ? ')         #F
  183 FORMAT(' -- NOM DU FICHIER DE LA S.D.E TABM  ? ')                 #F
  330 FORMAT(' -- NOM DU FICHIER A CREER ?')                            #F
 1000 FORMAT(' -- SOLUTION INITIALE CALCULEE : 1',/                     #F
     +       '    SOLUTION INITIALE NULLE    : 0 ?')                    #F
 1001 FORMAT(' -- VISCOSITE INITIALE (ANU) ? ',/,' -- VISCOSITE FINALE' #F
     +    ,'(AK2) ?',/,' -- PAS DE DIVISION POUR ATTEINDRE LA',         #F
     +        ' VISCOSITE FINALE (AK3) ?')                              #F
 1003 FORMAT(' -- NOMBRE D''ITERATIONS DE DIRECTIONS ALTERNEES (NCOI) ?'#F
     +,/,' -- NOMBRE D''ITERATIONS POUR UNE VALEUR DE LA VISCOSITE',    #F
     + ' (NTMA) ?',/,' -- NIGR NOMBRE D''ITERARIONS DU GRADIENT',       #F
     + ' CONJUGUE',' (NIGR)  ?')                                        #F
 1004 FORMAT(' -- PARAMETRE DE LA METHODE DES DIRECTIONS ALTERNEES',    #F
     +        ' (ALPHA)  ?')                                            #F
 1005 FORMAT(' -- VALEUR DU TEST D''ARRET (EPS) ?')                     #F
 1006 FORMAT(' -- PARAMETRE DE SAUVEGARDE DE LA SOLUTION (NITER) ?')    #F
 2000 FORMAT(1X,A,T50,'$ NOM DU FICHIER DE LA S.D.E TABM')              #F
 2010 FORMAT(1X,A,T50,'$ NOM DU FICHIER S.D.S B PRESSION')              #F
 2020 FORMAT(1X,A,T50,'$ NOM DU FICHIER S.D.S B VITESSE')               #F
C
      END
