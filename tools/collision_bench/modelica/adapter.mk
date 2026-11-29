include Probe.makefile

# Use the OpenModelica installation's header and runtime library paths.
# These geometry functions only need the C runtime, with no equation solver.
CFLAGS += -O3
modelica-collision-bench: query.o Probe_functions.o Probe_records.o
	$(CC) -o $@ $^ $(filter-out -llapack -lblas -lgfortran,$(LDFLAGS))
