      subroutine spstg (stg,str,lg)
      character*(*) str,stg,bsalch*1
      integer lg,i,l
      data bsalch/'\\'/
C     traitement des speciaux de postscript  ( ) \
C       '\\' car sous unix '\\' => '\'
      lg = 0
      l = len(str)
      do 10 i=1,len(stg)
        if(stg(i:i).eq.')'.or.stg(i:i).eq.'('.or.stg(i:i).eq.bsalch)then
          if(lg.ge.l-1) return
          lg = lg + 1
          str(lg:lg) = bsalch
        endif
        if(lg.ge.l) return
        lg=lg+1
        str(lg:lg) = stg(i:i)
10    continue
      end
 
