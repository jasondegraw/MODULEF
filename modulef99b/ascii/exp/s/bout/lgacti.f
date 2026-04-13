      logical function lgacti (act,type,ident,lident,x)
      integer act,lident,type
      character *255 ident
      real*8 x

      lgacti = .true.
      if(act.gt.0)then
        print*,'lgacti: act=',act,' Elle n''est pas nulle'              #FR
c       print*,'lgacti: act=',act,' It is not empty'                    #GB
        stop ' erreur appel action pb grammaire'                        #FR
c       stop ' error when call action: problem in grammaire'            #GB
      endif
      end 
