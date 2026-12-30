/* A long double has 64 bits in Ves, and 128 bits here. */
unsigned next_long(unsigned value)
{
    return value + sizeof(long double);
}

unsigned next_whole(unsigned value)
{
    return value * 65537 / 3;
}
