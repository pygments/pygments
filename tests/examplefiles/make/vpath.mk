include required.mk
-include generated.mk
sinclude optional.mk
vpath  %.c src
vpath  %.h header
EXEC=hello
SRC= hello.c main.c
OBJ= $(SRC:.c=.o)
override CFLAGS += -g
override LDFLAGS := -static

all: $(EXEC)

hello: $(OBJ)
        $(CC) -o $@ $^ $(LDFLAGS)

main.o: hello.h

sinclude_target: hello.h

%.o: %.c
        $(CC) -I header -o $@ \
        -c $< $(CFLAGS)
