-- =========================================================================
-- V2__seed_carddemo_data.sql
-- Real Seed Reference Data for CardDemo Core Accounts, Customers, and Cards
-- =========================================================================

INSERT INTO sec_users (user_id, password_hash, first_name, last_name, user_type, active_status)
VALUES
('USER0001', '$2a$10$7EqJtq98hPqEX7fNZaFWoO.8/qC/mQ9uFhJg1L6L2f3xW4Z0YqTKi', 'STANDARD', 'USER', 'USER', 'Y'),
('ADMIN', '$2a$10$7EqJtq98hPqEX7fNZaFWoO.8/qC/mQ9uFhJg1L6L2f3xW4Z0YqTKi', 'SYSTEM', 'ADMINISTRATOR', 'ADMIN', 'Y')
ON CONFLICT (user_id) DO NOTHING;
