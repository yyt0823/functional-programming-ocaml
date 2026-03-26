let open_account (pass : password) : bank_account =
  (* TODO: create any helper variables and/or functions *)
  let balance = ref 0 in
  let pw = pass in 
  let failed_attempts = ref 0 in 
  
  (* TODO: Implement deposit to add money to the account *)
  let deposit p amt = 
    if !failed_attempts == 3 then raise account_locked else
      
    if p = pw then 
      (failed_attempts := 0;

       if amt > 0 then
         balance := !balance + amt
       else
         raise negative_amount
      )
    else 
      (
        failed_attempts := !failed_attempts + 1;
        raise wrong_pass
      )
      
      
      
  in
  (* TODO: Implement show_balance for the account *)
  let show_balance p = 
    if !failed_attempts == 3 then raise account_locked else

    if p = pw then 
      (failed_attempts := 0;

       !balance)
    else 
      (
        failed_attempts := !failed_attempts + 1;
        raise wrong_pass
      )
        
  in
  (* TODO: Implement withdraw money for the account *)
  let withdraw p amt = 
    if !failed_attempts == 3 then raise account_locked else

    if p = pw then
      (failed_attempts := 0;
       if amt > 0 then
         if !balance > amt then
           balance := !balance - amt
         else raise not_enough_balance
       else
         raise negative_amount)
    else 
      (
        failed_attempts := !failed_attempts + 1;
        raise wrong_pass
      )
  in
  {
    withdraw;
    deposit;
    show_balance;
  }