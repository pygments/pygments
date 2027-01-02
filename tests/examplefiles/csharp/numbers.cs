public class CSharpNumbers
{
    public int[] TheInts = { 123, 10543765Lu, 0xFf, 0X1ba044fEL, 0x1ade3FE129AaUL, 0xabc, 0x123, 0b101, 0B10011010u, 0b111111110000UL, 0B111 };
    public float[] TheReals = { 1.234567, 1.3e5f, .3e5f, 2345E-20, 15D, 19.73M, 1.2F, 1.2f, .3e5F };
    public int[] SeparatedInts = { 1_000, 1__000UL, 0xFF_FF, 0X_FF__00uL, 0b_0010_1010, 0B11__00LU };
    public decimal[] SeparatedReals = { 1_000.25_00m, .12_34m, 1_2e+1_0m, 1_2.3_4E-5_6M, 1_000m };
    public int TrailingUnderscore = 1_;
}
