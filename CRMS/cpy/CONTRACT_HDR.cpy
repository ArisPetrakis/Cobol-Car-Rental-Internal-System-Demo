           05  CTR-ID                 PIC 9(12).
           05  CUST-ID                PIC 9(10).
           05  VEH-ID                 PIC 9(10).
           05  PICKUP-BRANCH-ID       PIC 9(4).
           05  DROP-BRANCH-ID         PIC 9(4).
           05  START-DT               PIC 9(8).
           05  DUE-DT                 PIC 9(8).
           05  RETURN-DT              PIC 9(8).
           05  RATE-CATEGORY          PIC X(3).
           05  RATE-DAILY-CENTS       PIC 9(9).
           05  CTR-STATUS             PIC X(1).   *> A=ACTIVE C=CLOSED D=OVERDUE X=CANCELED
           05  TOTAL-EST-CENTS        PIC 9(11).
           05  TOTAL-ACT-CENTS        PIC 9(11).
           05  CREATED-TS             PIC 9(14).
           05  CREATED-BY             PIC X(10).
           05  UPDATED-TS             PIC 9(14).
           05  UPDATED-BY             PIC X(10).
