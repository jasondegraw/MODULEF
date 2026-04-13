      integer function aldylg(m,lmot,p)
      integer m(*),lmot,p
c     longueur du tableau adresse en p dans d 
      aldylg= m((p-1)*lmot)/lmot
      end
