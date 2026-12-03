# Laravel for FORTRAN. Module order matters; this is FORTRAN, not magic.
FC      ?= gfortran
FFLAGS  ?= -std=f2018 -O2 -Wall -Wno-unused-dummy-argument -fimplicit-none
BUILD   := build
MODFLAG := -J$(BUILD)

FRAMEWORK := $(addprefix framework/,str.f90 http.f90 view.f90 routing.f90 middleware.f90 orm.f90 kernel.f90)
MODELS    := $(sort $(wildcard app/Models/*.f90))
CONTROLLERS := $(sort $(wildcard app/Http/Controllers/*.f90))
ROUTES    := routes/web.f90

LIB_SRC := $(FRAMEWORK) $(MODELS) $(CONTROLLERS) $(ROUTES)
LIB_OBJ := $(patsubst %.f90,$(BUILD)/%.o,$(LIB_SRC))

.PHONY: all clean test serve
all: public/index.cgi fortisan bin/migrate bin/tests

$(BUILD)/%.o: %.f90
	@mkdir -p $(dir $@)
	$(FC) $(FFLAGS) $(MODFLAG) -c $< -o $@

# Serialize: each object depends on the ones listed before it (module files).
define chain
$(word $(1),$(LIB_OBJ)): $(wordlist 1,$(shell expr $(1) - 1),$(LIB_OBJ))
endef
$(foreach i,$(shell seq 2 $(words $(LIB_OBJ))),$(eval $(call chain,$(i))))

public/index.cgi: $(LIB_OBJ) public/index.f90
	$(FC) $(FFLAGS) $(MODFLAG) $(LIB_OBJ) public/index.f90 -o $@

fortisan: $(BUILD)/framework/str.o fortisan.f90
	$(FC) $(FFLAGS) $(MODFLAG) $(BUILD)/framework/str.o fortisan.f90 -o $@

bin/migrate: $(LIB_OBJ) database/migrate.f90
	@mkdir -p bin
	$(FC) $(FFLAGS) $(MODFLAG) $(LIB_OBJ) database/migrate.f90 -o $@

bin/tests: $(LIB_OBJ) tests/test_framework.f90
	@mkdir -p bin
	$(FC) $(FFLAGS) $(MODFLAG) $(LIB_OBJ) tests/test_framework.f90 -o $@

test: all
	./fortisan test

serve: all
	./fortisan serve

clean:
	rm -rf $(BUILD) bin public/index.cgi fortisan
