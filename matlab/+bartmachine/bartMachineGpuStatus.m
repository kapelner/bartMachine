function status = bartMachineGpuStatus()
%bartmachine.bartMachineGpuStatus The GPU that predictions use (R's bart_machine_gpu_status()).
%   A line of text: the GPU that predicted last, or CPU and why; before the first prediction, what would be used.
%
%   See also bartmachine.setBartMachineGpu.
status = bartmachine.internal.utf8text(bartmachine.internal.bartmex('gpu_status'));
end
