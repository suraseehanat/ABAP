REPORT zsim_nights.
* Runs the jobs of the case one after the other on the same database and files.
START-OF-SELECTION.
  CALL FUNCTION 'ZSIM_RUN_JOBS'.
