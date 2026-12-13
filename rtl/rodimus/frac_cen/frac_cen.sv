//============================================================================
//
//  frac_cen.sv - fractional clock enable
//  Copyright (C) 2026 Rodimus
//
//  Permission is hereby granted, free of charge, to any person obtaining a
//  copy of this software and associated documentation files (the "Software"),
//  to deal in the Software without restriction, including without limitation
//  the rights to use, copy, modify, merge, publish, distribute, sublicense,
//  and/or sell copies of the Software, and to permit persons to whom the
//  Software is furnished to do so, subject to the following conditions:
//
//  The above copyright notice and this permission notice shall be included in
//  all copies or substantial portions of the Software.
//
//  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
//  FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
//  DEALINGS IN THE SOFTWARE.
//
//============================================================================
//
// A phase accumulator steps by n every clock; each time it reaches m, cen[0] fires for one clock (average rate
// clk x n / m, +-1 clock jitter). A W-bit counter of those pulses gives cen[k] = every 2^k-th cen[0] pulse, starting
// with the first one after power-up. Needs n <= m.
//
module frac_cen #(
    parameter int W = 2
)(
    input  logic          clk,
    input  logic    [9:0] n,
    input  logic    [9:0] m,
    output logic  [W-1:0] cen
);
    logic [10:0]  acc = '0;
    logic [W-1:0] cnt = '0;
    wire  [10:0]  sum = acc + {1'b0, n};
    wire          hit = sum >= {1'b0, m};

    always_ff @(posedge clk) begin
        acc  <= hit ? sum - {1'b0, m} : sum;
        cen  <= '0;
        if (hit) begin
            cnt <= cnt + 1'd1;
            for (int k = 0; k < W; k++)
                if ((cnt & W'((1 << k) - 1)) == '0) cen[k] <= 1'b1;
        end
    end
endmodule
