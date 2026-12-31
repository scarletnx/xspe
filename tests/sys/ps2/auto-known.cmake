# SPDX-License-Identifier: GPL-3.0-or-later
# ps2autotests' programs [PS2AUTOTESTS] that do not print all of the console's lines here yet, each with how many
# they do print (auto.cmake) and where they part. A mend raises its count, or takes the program off the list.
set(ps2_auto_known
    dma/vif/intstall=12             # a VIF stopped by a code's interrupt bit takes no data here: the console's
                                    # FIFO fills behind it; MARK with the bit does not stop the console's
    dma/vif/stcycl=464              # CYCLE's WL 0 is 256 on a console, 1 here
    dma/vif/unpack=48               # the same WL 0, and VPS while an UNPACK waits for its data
    kernel/ee/thread/exit=10        # a thread that ends has its first priority again
    kernel/ee/thread/resume=16      # a thread that is ready and does not run is in state 2, not 1
    kernel/ee/thread/stat=21        # the same state
    kernel/ee/thread/suspend=1      # SuspendThread on the caller itself: it runs on here until it waits
    kernel/ee/thread/terminate=16   # TerminateThread on a dormant thread is -1
    kernel/ee/thread/wakeup=13      # WakeupThread on the caller or on a dormant thread is -1, and not counted
    vu/lower/efu=15                 # CTC2 to CMSAR1 starts no VU1 program here: its results stay as they were
    vu/lower/random=13              # the same start
)
