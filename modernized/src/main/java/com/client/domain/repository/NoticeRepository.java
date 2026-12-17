package com.client.domain.repository;

import com.client.domain.model.Notice;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: NOTICE
 * @citation cpy/NOTICE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface NoticeRepository extends JpaRepository<Notice, String> {
}
